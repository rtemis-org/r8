//! The cells of the key columns of a table, read by blocks of rows: the input
//! of the keys of a join ([`crate::table::join`]). A key column is read as
//! the expressions of a rule read it, so that its type, the missing cells of
//! its type, a factor's levels, and the host's forms of dates and date-times
//! are those of a column that an expression reads.
//!
//! spec: R8/joins#keys

use std::borrow::Cow;

use super::Shown;
use super::calc::{KeyError, NotComputed};
use super::compile::{Expr, RowScope, Rows};
use super::eval::Scalar;
use super::rows::{Block, Eval, Held, NA_NUMBER, Numbers};
use crate::access::Access;
use crate::ir::{FieldType, TableDef};
use crate::metadata::TableMetadata;

/// A key column of a table: its name, its place among the table's columns,
/// its type, and its unit.
#[derive(Debug, Clone, PartialEq)]
pub struct KeyColumn {
    /// The column's name.
    pub name: String,
    /// Its place among the columns of the table, from 0.
    pub at: usize,
    /// Its type: the declared type of a declared column, and the stored or
    /// the computed type of another.
    pub ty: FieldType,
    /// Its unit, where it has one.
    pub unit: Option<String>,
}

/// The cells of a key column in a block of rows.
#[derive(Debug, Clone, PartialEq)]
pub enum KeyCells<'b, 'a> {
    /// Whole numbers that the host holds as one array, `i32::MIN` missing.
    Integers(&'b [i32]),
    /// Numbers, R's missing double missing: the doubles of a column of
    /// doubles, or the whole numbers of a column of integers that the host
    /// holds otherwise.
    Numbers(Cow<'b, [f64]>),
    /// Logicals: 0 `FALSE`, 1 `TRUE`, and above 1 missing.
    Logicals(Vec<u8>),
    /// The days of dates, or the microseconds of date-times or of civil
    /// date-times, `i64::MIN` missing.
    Instants(Vec<i64>),
    /// Texts, `None` missing.
    Texts(Vec<Option<Cow<'a, str>>>),
    /// The codes of a factor, from 1, a code outside its levels missing.
    Codes(Cow<'b, [i32]>),
    /// Every cell missing: a column that the table does not hold.
    Missing,
}

/// The key columns of a table, whose cells are read by blocks of rows.
pub struct KeyColumns<'a, A> {
    eval: Eval<'a, A>,
    /// The rows of the table.
    pub rows: usize,
    /// The names of every column of the table, in order.
    pub names: Vec<String>,
    /// The key columns, in the order of the keys.
    pub keys: Vec<KeyColumn>,
    /// The metadata of the table's columns, in order (`Access::table_metadata()`).
    pub meta: Cow<'a, TableMetadata>,
}

/// The key columns `by` of a valid value of the table `def`, in the order of
/// `by`: a name that `by` holds twice, that is no column of the table, or
/// whose cells do not read is [`NotComputed::Key`], and a table that does not
/// read [`NotComputed::Table`].
pub fn key_columns<'a, A: Access<'a>>(
    table: A,
    def: &TableDef,
    by: &[&str],
) -> Result<KeyColumns<'a, A>, NotComputed> {
    let t = table
        .table(&def.columns, def.open)
        .map_err(|f| NotComputed::Table(f.into_message()))?;
    let rows = t.rows as usize;
    let meta = table
        .table_metadata(&def.columns, &t)
        .map_err(|f| NotComputed::Table(f.into_message()))?;
    let held = Held::new(&def.columns, table, &t, &meta);
    let names: Vec<String> = held.names().map(str::to_string).collect();
    let mut cells = Vec::with_capacity(by.len());
    let mut keys = Vec::with_capacity(by.len());
    let earlier = crate::name_index::earlier(by.len(), |i| by[i]);
    for (i, name) in by.iter().enumerate() {
        if earlier[i].is_some() {
            return Err(NotComputed::Key(KeyError::Repeated {
                name: name.to_string(),
                at: i,
            }));
        }
        match held.column(name) {
            Some(Ok((cell, unit))) => {
                keys.push(KeyColumn {
                    name: name.to_string(),
                    at: t.find(name).first().unwrap_or(0),
                    ty: cell.ty.clone(),
                    unit,
                });
                cells.push(cell);
            }
            Some(Err(why)) => {
                return Err(NotComputed::Key(KeyError::Unread {
                    name: name.to_string(),
                    why,
                }));
            }
            None => {
                return Err(NotComputed::Key(KeyError::Unknown {
                    name: name.to_string(),
                    columns: names,
                }));
            }
        }
    }
    let of = Rows {
        invariant: Expr::Lit(Scalar::Null),
        when: None,
        cells,
        aggregates: 0,
    };
    let eval = Eval::new(&of, &|n| held.cells(n), rows, None, 1).map_err(NotComputed::unread)?;
    Ok(KeyColumns {
        eval,
        rows,
        names,
        keys,
        meta,
    })
}

impl<'a, A: Access<'a>> KeyColumns<'a, A> {
    /// The cells of the key `k` in the rows `lo..hi`.
    pub fn cells(&self, k: usize, lo: usize, hi: usize) -> KeyCells<'_, 'a> {
        if let Some(x) = self.eval.integers(k) {
            return KeyCells::Integers(&x[lo..hi]);
        }
        let missing = |s: &Option<Vec<u8>>, i: usize| s.as_ref().is_some_and(|s| s[i] != 0);
        match self.eval.cells(k, lo, hi) {
            Block::Number(x, s) => {
                let mut x = match x {
                    Numbers::Host(x) => Cow::Borrowed(x),
                    Numbers::Own(x) => Cow::Owned(x),
                };
                if s.as_ref().is_some_and(|s| s.iter().any(|&v| v != 0)) {
                    let x = x.to_mut();
                    for (i, v) in x.iter_mut().enumerate() {
                        if missing(&s, i) {
                            *v = NA_NUMBER;
                        }
                    }
                }
                KeyCells::Numbers(x)
            }
            Block::Bool(x) => KeyCells::Logicals(x),
            Block::Time(mut x, s, _) => {
                for (i, v) in x.iter_mut().enumerate() {
                    if missing(&s, i) {
                        *v = i64::MIN;
                    }
                }
                KeyCells::Instants(x)
            }
            Block::Text(x, s) => KeyCells::Texts(
                x.into_iter()
                    .enumerate()
                    .map(|(i, t)| (!missing(&s, i)).then_some(t))
                    .collect(),
            ),
            Block::Label(codes, _) => KeyCells::Codes(codes),
            Block::Nothing(_) | Block::One(_) => KeyCells::Missing,
        }
    }

    /// The whole numbers of the key `k`, a column of integers, where the host
    /// holds them as one array of the table's rows, `i32::MIN` missing.
    pub fn integers(&self, k: usize) -> Option<&'a [i32]> {
        self.eval.integers(k).map(|x| &x[..self.rows])
    }

    /// The doubles of the key `k`, a column of doubles, where the host holds
    /// them as one array of the table's rows, R's missing double missing.
    pub fn doubles(&self, k: usize) -> Option<&'a [f64]> {
        self.eval.doubles(k).map(|x| &x[..self.rows])
    }

    /// The levels of the key `k`, a column of a factor, in order.
    pub fn levels(&self, k: usize) -> Option<&[Cow<'a, str>]> {
        self.eval.levels(k)
    }

    /// Writes the host's keys of the texts of the key `k` from the row `lo`
    /// into `out`, keys that are equal exactly where the texts are, in this
    /// table and in any other (`Access::shared_text_keys()`), and 0 for a
    /// missing cell; `false` where the host has no such keys for the rows.
    pub fn shared_text_keys(&self, k: usize, lo: usize, out: &mut [usize]) -> bool {
        self.eval.shared_text_keys(k, lo, out)
    }

    /// Whether the texts of the key `k` at the rows `rows` have the host's
    /// keys that are equal exactly where the texts are, in this table and in
    /// any other (`Access::shared_text_keys_at()`); a missing cell has one.
    pub fn shared_text_keys_at(&self, k: usize, rows: &[u32]) -> bool {
        self.eval.shared_text_keys_at(k, rows)
    }

    /// Writes the host's keys of the texts of the key `k` from the row `lo`
    /// into `out`, of which equal ones have equal texts
    /// (`Access::text_keys()`), and 0 for a missing cell; `false` where the
    /// host has none.
    pub fn text_keys(&self, k: usize, lo: usize, out: &mut [usize]) -> bool {
        self.eval.text_keys(k, lo, out)
    }

    /// The cell of the row `r` of the key `k`, as a diagnosis shows it.
    pub fn shown_cell(&self, k: usize, r: usize) -> Shown {
        self.eval.shown_cell(k, r)
    }
}

/// The keys `by` of the group of the row `row`, from 0, of the valid value
/// `table` of the table `def`, as a message names the group: each key's name
/// and its cell in `s`, `` `k` = "a", `n` = 2 ``, the cell as
/// [`KeyColumns::shown_cell`] shows it: a double in its shortest exact form, a
/// date, a date-time in UTC, a civil date-time, a text or a factor's label, and
/// a missing cell. `None` where `by` is empty, `row` is no row of the table, or
/// a key does not read ([`key_columns`]).
/// spec: R8/raven#summaries, R8/class-system#declaring-types-in-r
pub fn group_shown<'a, A: Access<'a>>(
    table: A,
    def: &TableDef,
    by: &[&str],
    row: usize,
    s: &dyn crate::problem::Syntax,
) -> Option<String> {
    if by.is_empty() {
        return None;
    }
    let keys = key_columns(table, def, by).ok()?;
    if row >= keys.rows {
        return None;
    }
    let shown: Vec<String> = by
        .iter()
        .enumerate()
        .map(|(k, name)| format!("{} = {}", s.name(name), s.shown(&keys.shown_cell(k, row))))
        .collect();
    Some(shown.join(", "))
}
