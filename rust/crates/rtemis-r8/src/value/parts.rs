//! The cells that hold others.

use super::Cell;
use crate::access::{CSC_FORM, Form, Read, dimnames_form, too_deep};
use crate::ir::Literal;
use crate::message::group_digits;
use crate::problem::Problem;
use crate::rules::Shown;
use crate::semi_structured::SemiStructured;
use crate::table::join::MAX_ROWS;
use crate::table::owned::OwnedColumn;
use crate::validate::MAX_NESTING;

/// Whether a vector may have `n` items: as many as a table has rows, 2,147,483,647, so
/// that a vector becomes a column of a table without a check of its length. A longer one
/// is refused (`length_above_max`).
pub fn check_length(n: usize) -> Read<()> {
    match n as u64 > MAX_ROWS {
        true => Err(Form::problem(
            "length_above_max",
            Problem::LengthAtMost(MAX_ROWS),
            Some(Shown::Length(n as u64)),
        )),
        false => Ok(()),
    }
}

/// The levels of a cell that holds `cells`, one more than those of the deepest, or the
/// refusal of a level beyond [`MAX_NESTING`] (`too_deep`). Each part states its own, so
/// that no value made step by step nests deeper than a walk of it may go.
pub(super) fn depth_over<'a>(cells: impl IntoIterator<Item = &'a Cell>) -> Read<u32> {
    let deepest = cells.into_iter().map(Cell::depth).max().unwrap_or(0);
    match deepest >= MAX_NESTING {
        true => Err(too_deep()),
        false => Ok(deepest + 1),
    }
}

/// A vector of a type that is no scalar: a list, a map, or a value for each item.
#[derive(Debug)]
pub struct OwnedList {
    items: Box<[Cell]>,
    depth: u32,
}

impl OwnedList {
    /// The list of `items`, or the refusal of more than a vector has
    /// ([`check_length()`]) or of items that nest too deep.
    pub fn new(items: Vec<Cell>) -> Read<OwnedList> {
        check_length(items.len())?;
        let depth = depth_over(&items)?;
        let items = items.into();
        Ok(OwnedList { items, depth })
    }

    /// The items.
    pub fn items(&self) -> &[Cell] {
        &self.items
    }

    /// `call -> sentence`: why a host's array of numbers does not hold the items, as
    /// [`OwnedColumn::array()`] states it of a column. `call` is the host's call that
    /// reads the items as a list, which the sentence names.
    pub fn array_refusal(call: &str) -> String {
        format!(
            "The items must be numbers or true and false values to be read as an array, not vectors or values of a struct. `{call}` reads them as a list."
        )
    }

    pub(super) fn depth(&self) -> u32 {
        self.depth
    }
}

/// A map: its names, each once, and a value for each. The values of a
/// `type_btree_map()` of a scalar type are one column, and those of any other map a list,
/// whose items can state a zone each.
#[derive(Debug)]
pub struct OwnedMap {
    names: Box<[Box<str>]>,
    values: Cell,
    depth: u32,
}

impl OwnedMap {
    /// The map of `names` and `values`, a [`Cell::Column`] or a [`Cell::List`] of as many
    /// items, or the refusal of other values (`type_mismatch`), of a name given twice
    /// (`duplicate_key`), or of values that nest too deep.
    pub fn new(names: Vec<Box<str>>, values: Cell) -> Read<OwnedMap> {
        let (items, depth) = match &values {
            Cell::Column(x) => (x.len(), 1),
            Cell::List(x) => (x.items().len(), x.depth()),
            _ => (usize::MAX, 0),
        };
        if items != names.len() {
            let why = "a map must have one value for each of its names";
            return Err(Form::new("type_mismatch", why));
        }
        if crate::tree::first_repeated(names.iter()).is_some() {
            let why = "the names of a map must be distinct";
            return Err(Form::new("duplicate_key", why));
        }
        Ok(OwnedMap {
            names: names.into(),
            values,
            depth,
        })
    }

    /// The names, in order.
    pub fn names(&self) -> &[Box<str>] {
        &self.names
    }

    /// The values, a column or a list.
    pub fn values(&self) -> &Cell {
        &self.values
    }

    pub(super) fn depth(&self) -> u32 {
        self.depth
    }
}

/// The names of the dimensions of a matrix or an array: for each, a column of texts, or
/// `None` where it has none.
type Names = Option<Box<[Option<OwnedColumn>]>>;

/// Whether `names` fit the extents `shape`; none for no names at all.
fn check_names(names: Vec<Option<OwnedColumn>>, shape: &[u64]) -> Read<Names> {
    let fits = |(names, &extent): (&Option<OwnedColumn>, &u64)| match names {
        Some(x) => matches!(x, OwnedColumn::Character(_)) && x.len() as u64 == extent,
        None => true,
    };
    if names.iter().all(Option::is_none) {
        return Ok(None);
    }
    match names.len() == shape.len() && names.iter().zip(shape).all(fits) {
        true => Ok(Some(names.into())),
        false => Err(dimnames_form()),
    }
}

/// A dense matrix or an array, its cells in column-major order.
#[derive(Debug)]
pub struct OwnedDense {
    shape: Box<[u64]>,
    data: OwnedColumn,
    names: Names,
}

impl OwnedDense {
    /// The array of the extents `shape` and the cells `data`, whose dimensions `names`
    /// names, none for an empty vector, or the refusal of parts that disagree
    /// (`matrix_form`).
    pub fn new(
        shape: Vec<u64>,
        data: OwnedColumn,
        names: Vec<Option<OwnedColumn>>,
    ) -> Read<OwnedDense> {
        check_length(data.len())?;
        let cells = shape.iter().try_fold(1u64, |n, &d| n.checked_mul(d));
        if cells != Some(data.len() as u64) {
            let why = format!(
                "a matrix must have as many cells as its shape {shape:?} states, not {}",
                group_digits(data.len() as u64)
            );
            return Err(Form::new("matrix_form", why));
        }
        let names = check_names(names, &shape)?;
        let shape = shape.into();
        Ok(OwnedDense { shape, data, names })
    }

    /// The extent of each dimension.
    pub fn shape(&self) -> &[u64] {
        &self.shape
    }

    /// The cells, in column-major order.
    pub fn data(&self) -> &OwnedColumn {
        &self.data
    }

    /// The names of the dimensions, a column of texts for each that has them.
    pub fn names(&self) -> Option<&[Option<OwnedColumn>]> {
        self.names.as_deref()
    }
}

/// A sparse matrix in compressed sparse column form.
#[derive(Debug)]
pub struct OwnedSparse {
    shape: [u64; 2],
    offsets: OwnedColumn,
    rows: OwnedColumn,
    data: OwnedColumn,
    names: Names,
}

impl OwnedSparse {
    /// The matrix of the extents `shape`, the `offsets` of its columns, the row of each
    /// value, both integers from 0, and the values `data`, with `names` as
    /// [`OwnedDense::new()`] takes them, or the refusal of parts that disagree
    /// (`sparse_form`). The check of a value reads the offsets and the rows themselves.
    pub fn new(
        shape: [u64; 2],
        offsets: OwnedColumn,
        rows: OwnedColumn,
        data: OwnedColumn,
        names: Vec<Option<OwnedColumn>>,
    ) -> Read<OwnedSparse> {
        check_length(data.len())?;
        let integers = |x: &OwnedColumn| matches!(x, OwnedColumn::Integer(_));
        let agree = shape[1].checked_add(1) == Some(offsets.len() as u64)
            && rows.len() == data.len()
            && integers(&offsets)
            && integers(&rows);
        if !agree {
            return Err(Form::new("sparse_form", CSC_FORM));
        }
        Ok(OwnedSparse {
            shape,
            offsets,
            rows,
            data,
            names: check_names(names, &shape)?,
        })
    }

    /// The number of rows and of columns.
    pub fn shape(&self) -> [u64; 2] {
        self.shape
    }

    /// The offsets of the columns' values, one more than the columns.
    pub fn offsets(&self) -> &OwnedColumn {
        &self.offsets
    }

    /// The row of each value, from 0.
    pub fn rows(&self) -> &OwnedColumn {
        &self.rows
    }

    /// The values.
    pub fn data(&self) -> &OwnedColumn {
        &self.data
    }

    /// The names of the dimensions, a column of texts for each that has them.
    pub fn names(&self) -> Option<&[Option<OwnedColumn>]> {
        self.names.as_deref()
    }
}

/// A value of `type_semi_structured()`, with the levels that it nests.
#[derive(Debug)]
pub struct OwnedTree {
    value: SemiStructured,
    depth: u32,
}

impl OwnedTree {
    /// The tree of `value`, which nests no deeper than a value may.
    pub fn new(value: SemiStructured) -> OwnedTree {
        let depth = levels(value.as_literal());
        OwnedTree { value, depth }
    }

    /// The value.
    pub fn value(&self) -> &SemiStructured {
        &self.value
    }

    pub(super) fn depth(&self) -> u32 {
        self.depth
    }
}

/// The levels of lists and maps in `l`.
fn levels(l: &Literal) -> u32 {
    let over = |deepest: Option<u32>| 1 + deepest.unwrap_or(0);
    match l {
        Literal::List(xs) => over(xs.iter().map(levels).max()),
        Literal::Map(m) => over(m.iter().map(|(_, x)| levels(x)).max()),
        _ => 0,
    }
}
