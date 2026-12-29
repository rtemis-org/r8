//! The cells of the key columns of a table, read by blocks of rows: the input
//! of the keys of a join ([`crate::table::join`]). A key column is read as
//! the expressions of a rule read it, so that its type, the missing cells of
//! its type, a factor's levels, and the host's forms of dates and date-times
//! are those of a column that an expression reads.

use std::borrow::Cow;

use super::Shown;
use super::calc::{KeyError, NotComputed};
use super::compile::{Expr, Rows};
use super::eval::Scalar;
use super::rows::{Block, Eval, NA_NUMBER, Numbers, TableNotRead, typed_column};
use crate::access::Access;
use crate::ir::{FieldType, TableDef};
use crate::metadata::{ColumnKind, TableMetadata};
use crate::name_index::{Found, NameIndex};

/// A key column of a table: its name, its place among the table's columns,
/// its type, its unit, and whether its cells are withheld.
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
    /// The table's type marks it `sensitive`.
    pub sensitive: bool,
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
    /// The key columns, in the order of the keys.
    pub keys: Vec<KeyColumn>,
    /// The metadata of the table's columns, in order (`Access::table_metadata()`).
    pub meta: Cow<'a, TableMetadata>,
}

/// The key columns of a table beside the names of every column of the table,
/// for a call that reads columns other than its keys: a join, a pivot, and an
/// unpivot ([`key_columns_named`]). Its key columns are those of [`Deref`].
///
/// [`Deref`]: std::ops::Deref
pub(crate) struct NamedKeyColumns<'a, A> {
    /// The key columns.
    pub(crate) columns: KeyColumns<'a, A>,
    /// The names of every column of the table, in order, as the host holds
    /// them.
    pub(crate) names: Vec<Cow<'a, str>>,
}

impl<'a, A> std::ops::Deref for NamedKeyColumns<'a, A> {
    type Target = KeyColumns<'a, A>;
    fn deref(&self) -> &KeyColumns<'a, A> {
        &self.columns
    }
}

/// Why the key columns of a table do not read ([`key_columns()`]): a key, or
/// the table. A computation states it as [`NotComputed`].
#[derive(Debug, Clone, PartialEq)]
#[non_exhaustive]
pub enum KeysNotRead {
    /// A key named twice, that is no column, or whose cells do not read.
    Key(KeyError),
    /// The table does not read.
    Table(TableNotRead),
}

impl From<KeysNotRead> for NotComputed {
    fn from(e: KeysNotRead) -> NotComputed {
        match e {
            KeysNotRead::Key(k) => NotComputed::Key(k),
            KeysNotRead::Table(t) => NotComputed::Table(t),
        }
    }
}

impl From<KeysNotRead> for super::calc::NotGrouped {
    fn from(e: KeysNotRead) -> super::calc::NotGrouped {
        match e {
            KeysNotRead::Key(k) => super::calc::NotGrouped::Key(k),
            KeysNotRead::Table(t) => super::calc::NotGrouped::Table(t),
        }
    }
}

/// The key columns `by` of a valid value of the table `def`, in the order of
/// `by`: a name that `by` holds twice, that is no column of the table, or
/// whose cells do not read is [`KeysNotRead::Key`], and a table that does not
/// read [`KeysNotRead::Table`]. The table's columns are found by name
/// ([`Access::columns_by_name()`]), so that a host reads the columns of `by`
/// alone; the names of every column are read only for the refusal of a name
/// that is no column ([`KeyError::Unknown`]).
pub fn key_columns<'a, A: Access<'a>>(
    table: A,
    def: &TableDef,
    by: &[&str],
) -> Result<KeyColumns<'a, A>, KeysNotRead> {
    let c = table
        .columns_by_name(&def.columns, def.open, by)
        .map_err(|f| KeysNotRead::Table(f.into()))?;
    let every_name = || {
        table
            .table(&def.columns, def.open)
            .map(|t| t.columns.iter().map(|(n, _)| n.to_string()).collect())
            .map_err(|f| KeysNotRead::Table(f.into()))
    };
    read_keys(table, def, by, c, every_name)
}

/// The key columns `by` of a valid value of the table `def`, as
/// [`key_columns`] gives them, beside the names of every column of the table,
/// read whole ([`Access::table()`]).
pub(crate) fn key_columns_named<'a, A: Access<'a>>(
    table: A,
    def: &TableDef,
    by: &[&str],
) -> Result<NamedKeyColumns<'a, A>, KeysNotRead> {
    let unread = |f: crate::access::Form| KeysNotRead::Table(f.into());
    let t = table.table(&def.columns, def.open).map_err(unread)?;
    let meta = table.table_metadata(&def.columns, &t).map_err(unread)?;
    let c = crate::access::ColumnsByName::of_table(&t, meta, by);
    let every_name = || Ok(t.columns.iter().map(|(n, _)| n.to_string()).collect());
    let columns = read_keys(table, def, by, c, every_name)?;
    Ok(NamedKeyColumns {
        columns,
        names: t.columns.into_iter().map(|(n, _)| n).collect(),
    })
}

/// The key columns `by` of the columns `c` that a table holds by name, whose
/// every name `every_name` reads for the refusal of a name that is no column.
fn read_keys<'a, A: Access<'a>>(
    table: A,
    def: &TableDef,
    by: &[&str],
    c: crate::access::ColumnsByName<'a, A>,
    every_name: impl FnOnce() -> Result<Vec<String>, KeysNotRead>,
) -> Result<KeyColumns<'a, A>, KeysNotRead> {
    let rows = c.rows as usize;
    let meta = c.meta;
    let declared_index = NameIndex::new(def.columns.len());
    let earlier = crate::name_index::earlier(by.len(), |i| by[i]);
    let mut cells = Vec::with_capacity(by.len());
    let mut found = Vec::with_capacity(by.len());
    for (i, (&name, &(place, handle))) in by.iter().zip(&c.columns).enumerate() {
        if earlier[i].is_some() {
            return Err(KeysNotRead::Key(KeyError::Repeated {
                name: name.to_string(),
                at: i,
            }));
        }
        let unread = |why: TableNotRead| {
            KeysNotRead::Key(KeyError::Unread {
                name: name.to_string(),
                why,
            })
        };
        let (at, handle) = match (place, handle) {
            (Found::One(at), Some(h)) => (at, h),
            (Found::Repeated(_), _) => {
                return Err(unread(TableNotRead::RepeatedName(name.to_string())));
            }
            _ => {
                return Err(KeysNotRead::Key(KeyError::Unknown {
                    name: name.to_string(),
                    columns: every_name()?,
                }));
            }
        };
        let (cell, unit) = typed_column(
            &def.columns,
            &declared_index,
            &meta,
            table,
            at,
            name,
            handle,
        )
        .map_err(unread)?;
        cells.push(cell);
        found.push((at, handle, unit));
    }
    let of = Rows {
        invariant: Expr::Lit(Scalar::Null),
        when: None,
        cells,
        aggregates: 0,
        kept_missing: Vec::new(),
        refuses_nan: false,
    };
    let handle = |n: &str| match by.iter().position(|&b| b == n) {
        Some(k) => found[k].1,
        None => table.member(n),
    };
    let eval = Eval::new(&of, &handle, rows, None, 1)
        .map_err(|e| KeysNotRead::Table(TableNotRead::Rows(e)))?;
    // Each key column takes the name and the type of its cell, moved.
    let keys = of
        .cells
        .into_iter()
        .zip(found)
        .map(|(cell, (at, _, unit))| KeyColumn {
            name: cell.name.into_string(),
            at,
            ty: cell.ty,
            unit,
            sensitive: cell.sensitive,
        })
        .collect();
    Ok(KeyColumns {
        eval,
        rows,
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
            // The cells of a column are no strings that a function wrote.
            Block::Nothing(_) | Block::One(_) | Block::Written(..) => KeyCells::Missing,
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

    /// The days of the key `k`, a column of dates, or the seconds of the key
    /// `k`, a column of date-times, where the host holds them as one array of
    /// the table's doubles, R's missing double missing.
    pub(crate) fn instant_doubles(&self, k: usize) -> Option<&'a [f64]> {
        self.eval.instant_doubles(k).map(|x| &x[..self.rows])
    }

    /// The levels of the key `k`, a column of a factor, in order.
    pub fn levels(&self, k: usize) -> Option<&[Cow<'a, str>]> {
        self.eval.levels(k)
    }

    /// Whether the key `k` is a column of texts.
    pub fn is_text(&self, k: usize) -> bool {
        ColumnKind::of(&self.keys[k].ty) == Some(ColumnKind::Character)
    }

    /// The text of the row `r` of the key `k`, `None` where it is missing or the
    /// column holds no texts.
    pub fn text_at(&self, k: usize, r: usize) -> Option<Cow<'a, str>> {
        self.eval.text_at(k, r)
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

    /// The cell of the row `r` of the key `k`, as a diagnosis shows it, withheld
    /// in a `sensitive` column.
    pub fn shown_cell(&self, k: usize, r: usize) -> Shown {
        if self.keys[k].sensitive {
            return Shown::Sensitive;
        }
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
pub fn group_shown<'a, A: Access<'a>>(
    table: A,
    def: &TableDef,
    by: &[&str],
    row: usize,
    s: &dyn crate::problem::Syntax,
) -> Option<String> {
    Some(group_text(&group_cells(table, def, by, row)?, s))
}

/// The keys of [`group_shown()`], each its name and its cell, which
/// [`group_text()`] writes in the syntax of a host.
pub(crate) fn group_cells<'a, A: Access<'a>>(
    table: A,
    def: &TableDef,
    by: &[&str],
    row: usize,
) -> Option<Vec<(String, Shown)>> {
    if by.is_empty() {
        return None;
    }
    let keys = key_columns(table, def, by).ok()?;
    let cell = |(k, name): (usize, &&str)| (name.to_string(), keys.shown_cell(k, row));
    (row < keys.rows).then(|| by.iter().enumerate().map(cell).collect())
}

/// The keys `cells` of a group ([`group_cells()`]) as a message names it in `s`.
pub(crate) fn group_text(cells: &[(String, Shown)], s: &dyn crate::problem::Syntax) -> String {
    let cell = |(name, c): &(String, Shown)| format!("{} = {}", s.name(name), s.shown(c));
    cells.iter().map(cell).collect::<Vec<_>>().join(", ")
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::access::Json;
    use serde_json::{Value, json};

    /// The table `T` of the columns `a`, an integer, `b`, a character, and
    /// `c`, a double.
    fn def() -> TableDef {
        let column = |n: &str, kind: &str| json!({"name": n, "type": {"kind": kind}});
        crate::ir::json::test_support::from_value(
            json!({"name": "T", "version": 1, "columns": [
                column("a", "integer"), column("b", "character"), column("c", "double")
            ]}),
            &crate::rules::NoLookup,
        )
        .unwrap()
    }

    fn value() -> Value {
        json!({"$length": 2, "a": [2, 1], "b": ["x", "y"], "c": [0.5, 1.5]})
    }

    #[test]
    fn columns_by_name_places_each_name_among_all_the_columns() {
        let (t, v) = (def(), value());
        let x = Json::new(&v);
        let c = x
            .columns_by_name(&t.columns, t.open, &["c", "a", "z"])
            .unwrap();
        let whole = x.table(&t.columns, t.open).unwrap();
        let meta = x.table_metadata(&t.columns, &whole).unwrap();
        assert_eq!((c.rows, c.width), (2, 3));
        let found: Vec<Found> = c.columns.iter().map(|(f, _)| *f).collect();
        assert_eq!(found, [Found::One(2), Found::One(0), Found::Absent]);
        assert!(c.columns[2].1.is_none());
        assert_eq!(*c.meta, *meta);
    }

    #[test]
    fn key_columns_read_alone_and_with_every_name_agree() {
        let (t, v) = (def(), value());
        let x = Json::new(&v);
        let keys = key_columns(x, &t, &["c", "a"]).ok().unwrap();
        let named = key_columns_named(x, &t, &["c", "a"]).ok().unwrap();
        assert_eq!(keys.keys, named.keys);
        let at: Vec<usize> = keys.keys.iter().map(|k| k.at).collect();
        assert_eq!(at, [2, 0]);
        assert_eq!((keys.rows, keys.meta.len()), (2, 3));
        assert_eq!(named.names, ["a", "b", "c"]);
        let numbers = |x: &[f64]| KeyCells::Numbers(Cow::Owned(x.to_vec()));
        assert_eq!(keys.cells(0, 0, 2), numbers(&[0.5, 1.5]));
        assert_eq!(keys.cells(1, 0, 2), numbers(&[2.0, 1.0]));
        assert_eq!(named.cells(1, 0, 2), keys.cells(1, 0, 2));
    }

    #[test]
    fn a_key_that_is_no_column_is_refused_with_every_name() {
        let (t, v) = (def(), value());
        let x = Json::new(&v);
        let unknown = KeysNotRead::Key(KeyError::Unknown {
            name: "z".into(),
            columns: vec!["a".into(), "b".into(), "c".into()],
        });
        assert_eq!(key_columns(x, &t, &["a", "z"]).err(), Some(unknown.clone()));
        assert_eq!(key_columns_named(x, &t, &["a", "z"]).err(), Some(unknown));
        let twice = KeysNotRead::Key(KeyError::Repeated {
            name: "a".into(),
            at: 1,
        });
        assert_eq!(key_columns(x, &t, &["a", "a"]).err(), Some(twice));
    }

    #[test]
    fn a_value_that_is_no_table_is_refused_as_table_refuses_it() {
        let t = def();
        let v = json!(3);
        let x = Json::new(&v);
        let refused = TableNotRead::Form(x.table(&t.columns, t.open).err().unwrap());
        assert_eq!(
            key_columns(x, &t, &["a"]).err(),
            Some(KeysNotRead::Table(refused.clone()))
        );
        assert_eq!(
            key_columns_named(x, &t, &["a"]).err(),
            Some(KeysNotRead::Table(refused))
        );
    }
}
