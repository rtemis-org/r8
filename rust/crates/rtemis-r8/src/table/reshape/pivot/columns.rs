//! The columns of a pivot's result to gather ([`Pivoted::columns_to_gather()`]):
//! each column's source, its positions, and the cell that a cell that no row
//! gives takes, from `fill`, a factor's level of `fill`, or the entry's
//! aggregate of no rows.

use std::borrow::Cow;

use crate::access::{Access, MISSING_CODE};
use crate::table::gather::{
    CellStorage, Fill, FillValue, GatherColumn, GatherPositions, HostColumns,
};

use super::{Pivoted, Source};

/// The cell that the cells of a value column that no row gives take where the
/// call gives `fill`, decided in the check, where `fill` is read through
/// [`Access`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ValueFill {
    /// The cell of `fill` as the host holds it, in the column's storage: a
    /// number or a text.
    AsGiven,
    /// The code of the level of `fill` among the levels of the column, a
    /// factor; [`MISSING_CODE`] for a missing `fill`.
    Code(i32),
    /// The level of `fill`, which the levels of the column lack: its code,
    /// after the last level, and its label.
    NewLevel {
        /// The code, the number of the column's levels and 1.
        code: i32,
        /// The label.
        level: String,
    },
}

/// The cell that `fill` gives a value column whose levels, as the host holds
/// them, are `levels`, a factor's, or `None` for a column of another kind.
/// The label of `fill` is a text, or the label of a factor's code; the column
/// takes its code among `levels`, or the code after them with the label as a
/// new level. The check of `fill` against the column's type
/// (`check_field_access()`) admits a text or a factor for a factor's column
/// and refuses a label outside a declared factor's levels, so that a new
/// level is one of an open factor or one that the type declares and the
/// host's levels lack, as JSON's levels of the data. A `fill` of another
/// form, or a factor whose code names none of its levels, breaks that check
/// and panics.
pub fn value_fill<'a, A: Access<'a>>(fill: A, levels: Option<&[Cow<'_, str>]>) -> ValueFill {
    let Some(levels) = levels else {
        return ValueFill::AsGiven;
    };
    if fill.all_missing() || fill.is_absent() {
        return ValueFill::Code(MISSING_CODE);
    }
    // A text reads as a factor of the levels of its data; a factor of either
    // order as its own, the order that the check matched to the column's; and
    // a factor that states its levels in a document, without declared ones.
    let factor = [Some(&[][..]), None]
        .into_iter()
        .flat_map(|declared| [(declared, false), (declared, true)])
        .find_map(|(declared, ordered)| fill.factor(declared, ordered).ok())
        .unwrap_or_else(|| panic!("the `fill` of a factor's column is a text or a factor"));
    let mut code = MISSING_CODE;
    if !factor.codes.is_empty() {
        factor.codes.each_in(0, 1, |_, c| code = c);
    }
    if code == MISSING_CODE {
        return ValueFill::Code(MISSING_CODE);
    }
    let label = usize::try_from(code - 1)
        .ok()
        .and_then(|i| factor.levels.get(i))
        .unwrap_or_else(|| panic!("the code {code} of `fill` names one of its levels"));
    match levels.iter().position(|l| l == label) {
        Some(i) => ValueFill::Code(i as i32 + 1),
        None => ValueFill::NewLevel {
            code: levels.len() as i32 + 1,
            level: label.to_string(),
        },
    }
}

impl ValueFill {
    /// The fill of a factor's column, its code or its new level, and `None`
    /// for a cell taken as the host holds it.
    fn level<C, T>(&self, missing: FillValue<T>) -> Option<Fill<'_, C, T>> {
        match self {
            ValueFill::AsGiven => None,
            &ValueFill::Code(integer) => Some(Fill::Value(FillValue { integer, ..missing })),
            ValueFill::NewLevel { code, level } => Some(Fill::NewLevel { code: *code, level }),
        }
    }
}

impl Pivoted {
    /// The columns of the result to gather, in its order, over the host's
    /// columns, where `x(i)` is the column of `x` at `i`, read only for the
    /// columns that the result takes: each id column of `x` at the rows
    /// [`Pivoted::first`], each value column of `x` and each column of
    /// `aggregates`, the values of the
    /// entries over the cells that rows give, at the positions of its name
    /// ([`GatherPositions::PivotName`]). A column whose name holds a cell
    /// that no row gives takes, at such a cell, the cell of `fill`, the
    /// host's column of the call's `fill` of one cell; for a factor's
    /// column, the code of its level, or [`Fill::NewLevel`], a level that
    /// the column's levels lack, which the host appends to the new column's
    /// levels in [`HostColumns::finish()`]; without `fill`, the entry's
    /// aggregate of no rows, the cell of `no_rows[entry]`, or the missing
    /// cell. An entry of a factor type takes the integer of that cell as its
    /// code, and a text panics; [`Pivoted::columns_to_gather_with_levels()`]
    /// takes the level. The cell of `fill` and of an aggregate of no rows is read in
    /// the storage of the column it fills: a whole double for an integer
    /// column and an integer for a double column keep the value, and a
    /// missing cell stays missing. An aggregate of no rows and the aggregate
    /// over the cells are one expression of one type, so that they share
    /// one storage; a cell of `fill` or of `no_rows` that the column's
    /// storage does not keep breaks that contract and panics, as does one that
    /// the host gives in no array (`cell_in_storage()`).
    pub fn columns_to_gather<'a, H: HostColumns>(
        &'a self,
        x: &dyn Fn(usize) -> H::Column,
        aggregates: &[H::Column],
        no_rows: &[H::Column],
        fill: Option<H::Column>,
        host: &H,
    ) -> Vec<GatherColumn<'a, H>> {
        self.columns_to_gather_with_levels(x, aggregates, no_rows, fill, &[], host)
    }

    /// [`Pivoted::columns_to_gather()`] where a cell that no row gives takes
    /// `levels[entry]` in the column of an entry of a factor type:
    /// [`value_fill()`] of `fill`, or of the aggregate of no rows, among its
    /// levels; `None` or absent for another type.
    pub fn columns_to_gather_with_levels<'a, H: HostColumns>(
        &'a self,
        x: &dyn Fn(usize) -> H::Column,
        aggregates: &[H::Column],
        no_rows: &[H::Column],
        fill: Option<H::Column>,
        levels: &'a [Option<ValueFill>],
        host: &H,
    ) -> Vec<GatherColumn<'a, H>> {
        let missing = FillValue::missing(host);
        self.columns
            .iter()
            .map(|c| match c.source {
                Source::By(i) => GatherColumn {
                    from: x(i),
                    positions: GatherPositions::Rows(&self.first),
                    fill: None,
                },
                Source::Value { column, name } => GatherColumn {
                    from: x(column),
                    positions: GatherPositions::PivotName(self, name),
                    fill: self.absent[name].then(|| match (fill, self.fill_of(column)) {
                        (Some(f), Some(ValueFill::AsGiven)) => {
                            Fill::Value(cell_in_storage(host, f, x(column), missing, "fill"))
                        }
                        (_, f) => f
                            .and_then(|f| f.level(missing))
                            .unwrap_or(Fill::Value(missing)),
                    }),
                },
                Source::Aggregate { entry, name } => GatherColumn {
                    from: aggregates[entry],
                    positions: GatherPositions::PivotName(self, name),
                    fill: self.absent[name].then(|| {
                        let level = levels.get(entry).and_then(Option::as_ref);
                        if let Some(f) = level.and_then(|f| f.level(missing)) {
                            return f;
                        }
                        Fill::Value(match (fill, no_rows.get(entry)) {
                            (Some(f), _) => {
                                cell_in_storage(host, f, aggregates[entry], missing, "fill")
                            }
                            (None, Some(&none)) => cell_in_storage(
                                host,
                                none,
                                aggregates[entry],
                                missing,
                                "the aggregate of no rows",
                            ),
                            (None, None) => missing,
                        })
                    }),
                },
            })
            .collect()
    }

    /// The cell that `fill` gives the value column at the place `column` of
    /// `x`, decided in the check; `None` without `fill`.
    fn fill_of(&self, column: usize) -> Option<&ValueFill> {
        self.fills
            .iter()
            .find(|(c, _)| *c == column)
            .map(|(_, f)| f)
    }
}

/// The first cell of `cell`, a host's column, as the fill of the column `of`,
/// in each storage that it keeps: a double also as an integer where it is
/// whole, and an integer also as a double; `missing` where `cell` has no
/// cells or its first is a missing number, such as R's logical `NA`, the
/// missing value of every type. A double for an integer column is whole or
/// missing, and any other cell is for a column of its storage, as the check of
/// `fill` and the type of an aggregate state: another pair of storages
/// panics, naming `what`. The host gives numbers in an array, a copy where it
/// holds none: a `cell` of numbers without one panics, since its value would
/// be lost as a missing one.
fn cell_in_storage<H: HostColumns>(
    host: &H,
    cell: H::Column,
    of: H::Column,
    missing: FillValue<H::Text>,
    what: &str,
) -> FillValue<H::Text> {
    fn first<T: Copy>(cells: Option<&[T]>, what: &str) -> Option<T> {
        let Some(cells) = cells else {
            panic!("the host gives {what} in an array, from which the core reads its cell")
        };
        cells.first().copied()
    }
    use CellStorage::{Doubles, Integers, Integers64, TextCodes, Texts};
    let mut f = missing;
    let mut whole = true;
    let storage = host.storage(cell);
    match storage {
        Doubles => match first(host.f64_slice(cell), what) {
            Some(d) if d.to_bits() != crate::abi::NA_DOUBLE_BITS => {
                f.double = d;
                whole = d.fract() == 0.0 && d.abs() <= f64::from(i32::MAX);
                if whole {
                    f.integer = d as i32;
                }
            }
            _ => return f,
        },
        Integers => match first(host.i32_slice(cell), what) {
            Some(i) if i != crate::abi::NA_INTEGER => {
                f.integer = i;
                f.double = f64::from(i);
            }
            _ => return f,
        },
        Integers64 => match first(host.i64_slice(cell), what) {
            Some(i) if i != i64::MIN => f.integer64 = i,
            _ => return f,
        },
        Texts | TextCodes => match host.text_cell(cell, 0) {
            Some(t) => f.text = t,
            None => return f,
        },
    }
    let kept = match (host.storage(of), storage) {
        (Doubles, Doubles | Integers) => true,
        (Integers, Doubles | Integers) => whole,
        (Integers64, Integers64) | (Texts | TextCodes, Texts | TextCodes) => true,
        (Doubles | Integers | Integers64 | Texts | TextCodes, _) => false,
    };
    assert!(
        kept,
        "{what} keeps its value in the storage of the column it fills"
    );
    f
}

#[cfg(test)]
mod tests;
