//! A column of any kind that the core holds in its own memory.

use std::collections::HashSet;
use std::ops::Range;
use std::sync::Arc;

use super::host::NewColumn;
use super::{ArcSlice, TextColumn};
use crate::access::{DATE_MAX_DAYS, DATE_MIN_DAYS, POSIXCT_MICROS, is_na_real};
use crate::equal::{double_cells_equal, double_cells_equal_but_reasons};
use crate::ir::FieldType;
use crate::metadata::ColumnKind;

/// The cells of a column, one variant for each
/// [`ColumnKind`]. A clone and a slice share the
/// cells and copy none.
///
/// A column holds what its cells need to be read without its type: a factor its
/// levels and whether they are ordered, and a date-time its zone. The limits of
/// the cells, their ranges included, are the type's, against which
/// `r8validate()` checks them.
///
/// Two columns are equal where they have one kind and equal cells, by the
/// equality of values ([`crate::equal`]): a missing double equals a missing one
/// and a `NaN` a `NaN`; the zones of two date-times take no part; two factors
/// have the same levels in the same order, both ordered or both not.
#[derive(Debug, Clone)]
#[non_exhaustive]
pub enum OwnedColumn {
    /// Logicals.
    Logical(LogicalColumn),
    /// Integers; `i32::MIN` is missing.
    Integer(ArcSlice<i32>),
    /// Doubles; [`crate::access::is_na_real()`] tells a missing one from a
    /// `NaN`.
    Double(ArcSlice<f64>),
    /// Texts.
    Character(TextColumn),
    /// The days since 1970-01-01; `i32::MIN` is missing.
    Date(ArcSlice<i32>),
    /// Date-times, with their zone.
    DateTime(DateTimeColumn),
    /// The microseconds since the civil reading 1970-01-01 00:00:00;
    /// `i64::MIN` is missing.
    CivilDatetime(ArcSlice<i64>),
    /// The codes of a factor, with its levels and whether they are ordered.
    Factor(FactorColumn),
}

/// A column of logicals: 0, 1, or `i32::MIN`, a missing one.
#[derive(Debug, Clone)]
pub struct LogicalColumn(ArcSlice<i32>);

impl LogicalColumn {
    /// The column of `cells`, or what is wrong with them: a cell other than 0,
    /// 1, and `i32::MIN`.
    pub fn new(cells: ArcSlice<i32>) -> Result<LogicalColumn, String> {
        match cells.iter().position(|c| !matches!(c, 0 | 1 | &i32::MIN)) {
            Some(i) => Err(format!(
                "the logical at index {i}, from 0, is {}, which is neither 0, 1, nor missing",
                cells[i]
            )),
            None => Ok(LogicalColumn(cells)),
        }
    }

    /// The column of `cells` that a kernel of the core wrote, each 0, 1, or
    /// `i32::MIN`.
    pub(super) fn of_kernel(cells: ArcSlice<i32>) -> LogicalColumn {
        LogicalColumn(cells)
    }

    /// The cells.
    pub fn cells(&self) -> &ArcSlice<i32> {
        &self.0
    }

    /// Whether every cell is missing, as in a column that a host fills with its
    /// missing value of no type, which is the missing value of every kind.
    pub(super) fn all_missing(&self) -> bool {
        self.0.iter().all(|&c| c == i32::MIN)
    }
}

/// A column of date-times: the microseconds since 1970-01-01T00:00:00Z, of
/// which `i64::MIN` is missing, and the zone in which a host shows them.
#[derive(Debug, Clone)]
pub struct DateTimeColumn {
    cells: ArcSlice<i64>,
    zone: Option<Arc<str>>,
}

impl DateTimeColumn {
    /// The column of `cells` in the zone `zone`, `None` for an unset zone, or
    /// what is wrong with the zone: a name that the bundled IANA database does
    /// not hold, spelled as the database spells it ([`crate::zone::is_known()`]).
    pub fn new(cells: ArcSlice<i64>, zone: Option<Arc<str>>) -> Result<DateTimeColumn, String> {
        let unknown = zone.as_deref();
        match unknown.and_then(|z| crate::zone::unknown_text("the column", z)) {
            Some(why) => Err(why),
            None => Ok(DateTimeColumn { cells, zone }),
        }
    }

    /// The column of `cells` that a kernel of the core wrote, in `zone`, a zone
    /// that the bundled database holds.
    pub(super) fn of_kernel(cells: ArcSlice<i64>, zone: Option<Arc<str>>) -> DateTimeColumn {
        DateTimeColumn { cells, zone }
    }

    /// The cells.
    pub fn cells(&self) -> &ArcSlice<i64> {
        &self.cells
    }

    /// The zone, `None` where it is unset.
    pub fn zone(&self) -> Option<&str> {
        self.zone.as_deref()
    }

    /// The zone, as the columns share it.
    pub(super) fn zone_shared(&self) -> Option<&Arc<str>> {
        self.zone.as_ref()
    }
}

/// A column of a factor: the code of each cell, the place of its level from 1,
/// or `i32::MIN`, a missing one; the levels, each once; and whether the factor is
/// ordered.
#[derive(Debug, Clone)]
pub struct FactorColumn {
    codes: ArcSlice<i32>,
    levels: Arc<[Box<str>]>,
    ordered: bool,
}

impl FactorColumn {
    /// The column of `codes` into `levels`, an ordered factor
    /// where `ordered`, or what is wrong with them: a level that repeats or that
    /// holds a NUL character, or a code that names no level. The sentence quotes no
    /// level, which is content of the column.
    pub fn new(
        codes: ArcSlice<i32>,
        levels: Arc<[Box<str>]>,
        ordered: bool,
    ) -> Result<FactorColumn, String> {
        let mut seen = HashSet::with_capacity(levels.len());
        if let Some(k) = levels.iter().position(|l| !seen.insert(l)) {
            return Err(format!(
                "the level at index {k}, from 0, repeats an earlier level"
            ));
        }
        if let Some(k) = levels.iter().position(|l| l.contains('\0')) {
            return Err(format!(
                "the level at index {k}, from 0, holds a NUL character, which no text holds"
            ));
        }
        let valid = |&c: &i32| c == i32::MIN || (c >= 1 && c as usize <= levels.len());
        if let Some(i) = codes.iter().position(|c| !valid(c)) {
            return Err(format!(
                "the code at index {i}, from 0, is {}, and the factor has {} levels",
                codes[i],
                levels.len()
            ));
        }
        Ok(FactorColumn {
            codes,
            levels,
            ordered,
        })
    }

    /// The column of `codes` that a kernel of the core wrote, each the code of
    /// one of `levels`, of which none repeats, or `i32::MIN`.
    pub(super) fn of_kernel(
        codes: ArcSlice<i32>,
        levels: Arc<[Box<str>]>,
        ordered: bool,
    ) -> FactorColumn {
        FactorColumn {
            codes,
            levels,
            ordered,
        }
    }

    /// The codes.
    pub fn codes(&self) -> &ArcSlice<i32> {
        &self.codes
    }

    /// The levels, in order.
    pub fn levels(&self) -> &Arc<[Box<str>]> {
        &self.levels
    }

    /// Whether the factor is ordered.
    pub fn is_ordered(&self) -> bool {
        self.ordered
    }

    /// Takes the list `levels`, equal to its own, in place of its own.
    pub(super) fn share_levels(&mut self, levels: &Arc<[Box<str>]>) {
        debug_assert_eq!(self.levels, *levels);
        self.levels = Arc::clone(levels);
    }
}

/// The cells of a column that a host's array of numbers or logicals holds as
/// they are ([`OwnedColumn::array()`]).
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum ArrayCells<'a> {
    /// Logicals, each 0 or 1.
    Logical(&'a [i32]),
    /// Integers.
    Integer(&'a [i32]),
    /// Doubles.
    Double(&'a [f64]),
}

impl OwnedColumn {
    /// `(column, call) -> cells`: the cells for a host's array of numbers or logicals,
    /// without a copy, such as a buffer of Python; or, as a sentence, why such an
    /// array does not hold them: a column of another kind, or one with a missing
    /// cell, which the array would hold as a number. A `NaN`, a missing cell whose reason
    /// is "NaN", is the array's own missing value and passes. `call` is the host's call that
    /// reads the column as a list, such as `list(column)`, which the sentence names.
    pub fn array(&self, call: &str) -> Result<ArrayCells<'_>, String> {
        let (cells, missing) = match self {
            OwnedColumn::Logical(x) => (ArrayCells::Logical(&x.0), x.0.contains(&i32::MIN)),
            OwnedColumn::Integer(x) => (ArrayCells::Integer(x), x.contains(&i32::MIN)),
            OwnedColumn::Double(x) => (ArrayCells::Double(x), x.iter().any(|&x| is_na_real(x))),
            _ => {
                let held = match self.kind() {
                    kind @ ColumnKind::Factor { .. } => kind.noun(),
                    kind => kind.plural(),
                };
                return Err(format!(
                    "The column must hold numbers or true and false values to be read as an array, not {held}. `{call}` reads it as a list."
                ));
            }
        };
        if missing {
            let but_nan = match self {
                OwnedColumn::Double(_) => " other than NaN",
                _ => "",
            };
            return Err(format!(
                "The column must hold no missing values{but_nan} to be read as an array. `{call}` reads it as a list, which keeps them."
            ));
        }
        Ok(cells)
    }

    /// The kind of the cells.
    pub fn kind(&self) -> ColumnKind {
        match self {
            OwnedColumn::Logical(_) => ColumnKind::Logical,
            OwnedColumn::Integer(_) => ColumnKind::Integer,
            OwnedColumn::Double(_) => ColumnKind::Double,
            OwnedColumn::Character(_) => ColumnKind::Character,
            OwnedColumn::Date(_) => ColumnKind::Date,
            OwnedColumn::DateTime(_) => ColumnKind::DateTime,
            OwnedColumn::CivilDatetime(_) => ColumnKind::CivilDatetime,
            OwnedColumn::Factor(x) => ColumnKind::Factor { ordered: x.ordered },
        }
    }

    /// The type that a raven stores for the column: the levels and the ordered flag
    /// of a factor, and the zone of a date-time, with missing cells; `None` for a
    /// column of the default type of its kind ([`ColumnKind::default_type()`]).
    #[doc(hidden)]
    pub fn stored_type(&self) -> Option<FieldType> {
        let ty = match self {
            OwnedColumn::DateTime(x) => FieldType::Posixct {
                zone: Some(x.zone()?.into()),
                round_to_microsecond: false,
            },
            OwnedColumn::Factor(x) => FieldType::Factor {
                levels: x.levels().to_vec().into(),
                ordered: x.is_ordered(),
                missing: false,
            },
            _ => return None,
        };
        Some(crate::ir::build::with_missing(ty, true))
    }

    /// The number of cells.
    pub fn len(&self) -> usize {
        match self {
            OwnedColumn::Logical(x) => x.0.len(),
            OwnedColumn::Integer(x) | OwnedColumn::Date(x) => x.len(),
            OwnedColumn::Double(x) => x.len(),
            OwnedColumn::Character(x) => x.len(),
            OwnedColumn::DateTime(x) => x.cells.len(),
            OwnedColumn::CivilDatetime(x) => x.len(),
            OwnedColumn::Factor(x) => x.codes.len(),
        }
    }

    /// Whether the column has no cell.
    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    /// Whether each cell is within the limits that every type of the kind has:
    /// the days of a date, the microseconds of a date-time and of a civil one,
    /// and a text without a NUL character. The other kinds have none.
    pub(super) fn within_limits(&self) -> bool {
        let instants = |x: &[i64]| {
            let within =
                |&m: &i64| m == i64::MIN || (-POSIXCT_MICROS..=POSIXCT_MICROS).contains(&m);
            x.iter().fold(true, |ok, m| ok & within(m))
        };
        let days = DATE_MIN_DAYS as i32..=DATE_MAX_DAYS as i32;
        match self {
            OwnedColumn::Date(x) => {
                (x.iter()).fold(true, |ok, d| ok & (*d == i32::MIN || days.contains(d)))
            }
            OwnedColumn::DateTime(x) => instants(&x.cells),
            OwnedColumn::CivilDatetime(x) => instants(x),
            OwnedColumn::Character(x) => !x.any_nul(),
            _ => true,
        }
    }

    /// The bytes of the cells; the levels of a factor and a zone are left out,
    /// since other columns may share them.
    pub fn held_bytes(&self) -> u64 {
        match self {
            OwnedColumn::Logical(x) => x.0.held_bytes(),
            OwnedColumn::Integer(x) | OwnedColumn::Date(x) => x.held_bytes(),
            OwnedColumn::Double(x) => x.held_bytes(),
            OwnedColumn::Character(x) => x.held_bytes(),
            OwnedColumn::DateTime(x) => x.cells.held_bytes(),
            OwnedColumn::CivilDatetime(x) => x.held_bytes(),
            OwnedColumn::Factor(x) => x.codes.held_bytes(),
        }
    }

    /// The column of `cells`, taken from columns of the kind of this one, with
    /// its zone, whether it is ordered, and its levels, or `levels` in their
    /// place.
    pub(super) fn completed(
        &self,
        cells: NewColumn,
        levels: Option<Arc<[Box<str>]>>,
    ) -> OwnedColumn {
        use NewColumn::{Doubles, Integers, Integers64, Texts};
        match (self, cells) {
            (OwnedColumn::Logical(_), Integers(x)) => {
                OwnedColumn::Logical(LogicalColumn::of_kernel(x.into()))
            }
            (OwnedColumn::Integer(_), Integers(x)) => OwnedColumn::Integer(x.into()),
            (OwnedColumn::Date(_), Integers(x)) => OwnedColumn::Date(x.into()),
            (OwnedColumn::Factor(f), Integers(x)) => {
                let levels = levels.unwrap_or_else(|| Arc::clone(&f.levels));
                OwnedColumn::Factor(FactorColumn::of_kernel(x.into(), levels, f.ordered))
            }
            (OwnedColumn::Double(_), Doubles(x)) => OwnedColumn::Double(x.into()),
            (OwnedColumn::DateTime(t), Integers64(x)) => {
                OwnedColumn::DateTime(DateTimeColumn::of_kernel(x.into(), t.zone.clone()))
            }
            (OwnedColumn::CivilDatetime(_), Integers64(x)) => OwnedColumn::CivilDatetime(x.into()),
            (OwnedColumn::Character(_), Texts(x)) => OwnedColumn::Character(x),
            (OwnedColumn::Character(t), Integers(x)) => OwnedColumn::Character(t.with_codes(x)),
            _ => unreachable!("a new column has the storage of its source"),
        }
    }

    /// The cells at the positions `range`, without a copy, with the levels,
    /// their order, or the zone of the column.
    ///
    /// # Panics
    ///
    /// Panics where `range` ends before its start or beyond the column.
    pub fn slice(&self, range: Range<usize>) -> OwnedColumn {
        match self {
            OwnedColumn::Logical(x) => OwnedColumn::Logical(LogicalColumn(x.0.slice(range))),
            OwnedColumn::Integer(x) => OwnedColumn::Integer(x.slice(range)),
            OwnedColumn::Double(x) => OwnedColumn::Double(x.slice(range)),
            OwnedColumn::Character(x) => OwnedColumn::Character(x.slice(range)),
            OwnedColumn::Date(x) => OwnedColumn::Date(x.slice(range)),
            OwnedColumn::DateTime(x) => OwnedColumn::DateTime(DateTimeColumn {
                cells: x.cells.slice(range),
                zone: x.zone.clone(),
            }),
            OwnedColumn::CivilDatetime(x) => OwnedColumn::CivilDatetime(x.slice(range)),
            OwnedColumn::Factor(x) => OwnedColumn::Factor(FactorColumn {
                codes: x.codes.slice(range),
                levels: Arc::clone(&x.levels),
                ordered: x.ordered,
            }),
        }
    }
}

impl PartialEq for OwnedColumn {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (OwnedColumn::Logical(x), OwnedColumn::Logical(y)) => x.0[..] == y.0[..],
            (OwnedColumn::Integer(x), OwnedColumn::Integer(y))
            | (OwnedColumn::Date(x), OwnedColumn::Date(y)) => x[..] == y[..],
            (OwnedColumn::Double(x), OwnedColumn::Double(y)) => {
                x.len() == y.len() && double_cells_equal(x, y)
            }
            (OwnedColumn::Character(x), OwnedColumn::Character(y)) => x == y,
            (OwnedColumn::DateTime(x), OwnedColumn::DateTime(y)) => x.cells[..] == y.cells[..],
            (OwnedColumn::CivilDatetime(x), OwnedColumn::CivilDatetime(y)) => x[..] == y[..],
            (OwnedColumn::Factor(x), OwnedColumn::Factor(y)) => {
                x.ordered == y.ordered && x.levels == y.levels && x.codes[..] == y.codes[..]
            }
            _ => false,
        }
    }
}

impl Eq for OwnedColumn {}

impl OwnedColumn {
    /// Whether the columns are equal where two missing cells are equal whatever their
    /// reasons, so that a `NaN` equals a missing cell.
    pub fn equal_but_reasons(&self, other: &OwnedColumn) -> bool {
        match (self, other) {
            (OwnedColumn::Double(x), OwnedColumn::Double(y)) => {
                x.len() == y.len() && double_cells_equal_but_reasons(x, y)
            }
            _ => self == other,
        }
    }
}

#[cfg(test)]
mod tests;
