//! A write of cells into a column that the core owns.

use std::borrow::Cow;

use super::host::{NEW, NewColumn, TEXTS, new_bytes, stored_bytes};
use super::results::{checked, stored_as};
use super::table::agrees;
use super::{OwnedColumn, TableError, TextBuilder, TextColumn};
use crate::access::HostZone;
use crate::ir::FieldType;
use crate::memory::{Budget, MemoryRefusal, try_collect};
use crate::table::assign::cells::type_of_cells;
use crate::table::part::number_rows;
use crate::validate::Change;

/// The part of a call's memory that the cells to write take, in the storage of
/// their column.
const CELLS: &str = "the cells to write";

/// The part that the rows of the texts to write take, each with its cell.
const PLACES: &str = "the rows to write";

impl OwnedColumn {
    /// The column with the cells of `rows`, positions from 0, set to `cells`: one
    /// cell for every row, or one for each row in order, of which the last holds
    /// where a row repeats. The column has the name `name` and the type `ty`, and
    /// keeps its storage, its levels, and its zone: the new cells are held
    /// against the type and stored as the column stores its own, and the second
    /// part holds that change, as [`super::OwnedTable::from_rename()`] gives it.
    ///
    /// The refusal is that of the memory of the new column, which `budget`
    /// admits; or of the cells that the type does not take, each at its row, which
    /// withholds a cell where the column is `sensitive`; or of levels that an open
    /// factor does not have.
    ///
    /// The column enters its table through [`super::OwnedTable::from_assign()`],
    /// which checks a unique column over every row. Neither checks a rule: the
    /// caller holds the part of the write against its rules
    /// ([`crate::table::assign::Part`]).
    ///
    /// # Panics
    ///
    /// Panics where a row is none of the column, and where `cells` are neither
    /// one nor as many as `rows`.
    pub fn with_cells(
        &self,
        rows: &[u32],
        cells: &OwnedColumn,
        name: &str,
        ty: &FieldType,
        sensitive: bool,
        budget: &Budget<'_>,
    ) -> Result<(OwnedColumn, Vec<Change>), TableError> {
        assert!(
            cells.len() == 1 || cells.len() == rows.len(),
            "one cell, or one for each row"
        );
        let zone = match self {
            OwnedColumn::DateTime(x) => Some(match x.zone() {
                Some(zone) => HostZone::Named(zone.into()),
                None => HostZone::Unset,
            }),
            _ => None,
        };
        let ty = type_of_cells(Cow::Borrowed(ty), zone.as_ref());
        let changes = checked(cells, name, &ty, false, sensitive).map_err(|why| match why {
            TableError::Invalid(mut errors) => {
                number_rows(&mut errors, rows, cells.len());
                TableError::Invalid(errors)
            }
            other => other,
        })?;
        let (mut budget, mut stored) = (Cow::Borrowed(budget), Cow::Borrowed(cells));
        if !agrees(cells, Some(&ty)) {
            let bytes = stored_bytes(&ty, cells.len());
            budget.admit(CELLS, bytes)?;
            budget = Cow::Owned(budget.holding(CELLS, bytes));
            stored = Cow::Owned(stored_as(cells, name, &ty, CELLS)?);
        }
        if !same_storage(self, &stored) {
            return Err(TableError::Parts(
                "the cells have other levels than the column".to_string(),
            ));
        }
        Ok((spliced(self, rows, &stored, &budget)?, changes))
    }
}

/// Whether two columns have one kind, one list of levels, and one zone.
fn same_storage(x: &OwnedColumn, y: &OwnedColumn) -> bool {
    match (x, y) {
        (OwnedColumn::Factor(a), OwnedColumn::Factor(b)) => {
            a.is_ordered() == b.is_ordered() && a.levels() == b.levels()
        }
        (OwnedColumn::DateTime(a), OwnedColumn::DateTime(b)) => a.zone() == b.zone(),
        _ => x.kind() == y.kind(),
    }
}

/// A copy of `x` whose cells at `rows` are those of `cells`, of one storage.
fn spliced(
    x: &OwnedColumn,
    rows: &[u32],
    cells: &OwnedColumn,
    budget: &Budget<'_>,
) -> Result<OwnedColumn, MemoryRefusal> {
    fn numbers<T: Copy>(x: &[T], rows: &[u32], cells: &[T]) -> Result<Vec<T>, MemoryRefusal> {
        let mut out = try_collect(x.iter().copied(), NEW)?;
        for (k, &row) in rows.iter().enumerate() {
            out[row as usize] = cells[if cells.len() == 1 { 0 } else { k }];
        }
        Ok(out)
    }
    let bytes = new_bytes(x, x.len());
    budget.admit(NEW, bytes)?;
    let new = if let (OwnedColumn::Character(x), OwnedColumn::Character(y)) = (x, cells) {
        NewColumn::Texts(texts(x, rows, y, &budget.holding(NEW, bytes))?)
    } else if let (Some(x), Some(y)) = (x.f64_slice(), cells.f64_slice()) {
        NewColumn::Doubles(numbers(x, rows, y)?)
    } else if let (Some(x), Some(y)) = (x.i64_slice(), cells.i64_slice()) {
        NewColumn::Integers64(numbers(x, rows, y)?)
    } else {
        let (Some(x), Some(y)) = (x.i32_slice(), cells.i32_slice()) else {
            unreachable!("columns of one storage")
        };
        NewColumn::Integers(numbers(x, rows, y)?)
    };
    Ok(x.completed(new, None))
}

/// [`spliced()`] of texts: the cells between two rows written are copied as one
/// block.
fn texts(
    x: &TextColumn,
    rows: &[u32],
    cells: &TextColumn,
    budget: &Budget<'_>,
) -> Result<TextColumn, MemoryRefusal> {
    let cell = |k: usize| if cells.len() == 1 { 0 } else { k };
    // Each row once, in order, with its last cell.
    let places = rows.len() as u64 * 16;
    budget.admit(PLACES, places)?;
    let budget = budget.holding(PLACES, places);
    let mut at: Vec<(usize, usize)> =
        try_collect(rows.iter().map(|&r| r as usize).zip(0..rows.len()), PLACES)?;
    at.sort_unstable_by_key(|&(row, k)| (row, std::cmp::Reverse(k)));
    at.dedup_by_key(|&mut (row, _)| row);
    let replaced: u64 = at.iter().map(|&(row, _)| x.byte_len(row)).sum();
    let given: u64 = at.iter().map(|&(_, k)| cells.byte_len(cell(k))).sum();
    let bytes = x.text_bytes() - replaced + given;
    budget.admit(TEXTS, bytes)?;
    let mut out = TextBuilder::with_capacity(x.len(), NEW)?;
    out.reserve_bytes(bytes, TEXTS)?;
    let mut next = 0;
    for (row, k) in at {
        out.append(&x.slice(next..row));
        out.push_cell(cells.get(cell(k)));
        next = row + 1;
    }
    out.append(&x.slice(next..x.len()));
    out.finish()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::abi::NA_DOUBLE_BITS;
    use crate::ir::{DoubleType, IntegerType};
    use crate::memory::MemoryLimit;
    use crate::table::owned::{DateTimeColumn, FactorColumn};

    fn integers(x: &[i32]) -> OwnedColumn {
        OwnedColumn::Integer(x.to_vec().into())
    }

    fn doubles(x: &[f64]) -> OwnedColumn {
        OwnedColumn::Double(x.to_vec().into())
    }

    fn characters(x: &[Option<&str>]) -> OwnedColumn {
        OwnedColumn::Character(x.iter().copied().collect())
    }

    fn factor(codes: &[i32], levels: [&str; 2]) -> OwnedColumn {
        let codes = codes.to_vec().into();
        OwnedColumn::Factor(FactorColumn::new(codes, levels.map(Box::from).into(), false).unwrap())
    }

    /// The outcome of a write of `cells` at `rows` of `x`, a column `w` of `ty`,
    /// within `bytes` bytes: the column with the codes of its changes, or the
    /// codes and the paths of its problems, or another refusal.
    fn write(
        x: &OwnedColumn,
        rows: &[u32],
        cells: &OwnedColumn,
        ty: &FieldType,
        bytes: u64,
    ) -> Result<(OwnedColumn, Vec<&'static str>), String> {
        let budget = Budget::new("R8::set", MemoryLimit::Bytes(bytes));
        match x.with_cells(rows, cells, "w", ty, false, &budget) {
            Ok((x, c)) => Ok((x, c.iter().map(|c| c.code).collect())),
            Err(TableError::Invalid(e)) => {
                let each = e.iter().map(|e| format!("{} {}", e.path, e.code));
                Err(each.collect::<Vec<_>>().join(", "))
            }
            Err(TableError::Memory(_)) => Err("memory".to_string()),
            Err(other) => Err(format!("{other:?}")),
        }
    }

    #[test]
    fn cells_take_the_storage_of_their_column() {
        let double = FieldType::Double(DoubleType::default());
        let integer = FieldType::Integer(IntegerType::default());
        let x = doubles(&[1.0, 2.0, 3.0]);
        let na = f64::from_bits(NA_DOUBLE_BITS);
        // A repeated row holds its last cell.
        let made = write(&x, &[2, 0, 2], &integers(&[7, 8, 9]), &double, 48);
        let want = (doubles(&[8.0, 2.0, 9.0]), vec!["stored_as_double"]);
        assert_eq!(made, Ok(want));
        assert_eq!(
            write(&x, &[0], &doubles(&[5.0]), &double, 23),
            Err("memory".into())
        );
        let made = write(&x, &[2, 0, 2], &integers(&[7, 8, 9]), &double, 47);
        assert_eq!(made, Err("memory".into()));
        let y = integers(&[1, 2, 3]);
        let made = write(&y, &[1, 2], &doubles(&[4.0]), &integer, 16);
        let want = (integers(&[1, 4, 4]), vec!["stored_as_integer"]);
        assert_eq!(made, Ok(want));
        // A problem stands at its row, not at its place among the cells.
        let made = write(&y, &[0, 2], &doubles(&[4.0, 1.5]), &integer, 12);
        assert_eq!(made, Err("/w/2 not_integer".into()));
        let made = write(&x, &[1], &doubles(&[na]), &double, 24);
        assert_eq!(made, Err("/w/1 missing_value".into()));
    }

    #[test]
    fn texts_are_written_between_blocks() {
        let ty = crate::ir::build::with_na(FieldType::Character(Default::default()), true);
        let given = [Some("a"), None, Some("éé"), Some(""), Some("z")];
        let x = characters(&[&[Some("before")], &given[..]].concat()).slice(1..6);
        let cells = characters(&[Some("new"), None, Some("last")]);
        for rows in [[0, 2, 4], [4, 1, 1], [1, 2, 3]] {
            let mut want = given;
            let new = [Some("new"), None, Some("last")];
            rows.iter()
                .zip(new)
                .for_each(|(&r, c)| want[r as usize] = c);
            let bytes = want.iter().flatten().map(|t| t.len() as u64).sum::<u64>();
            let made = write(&x, &rows, &cells, &ty, 5 * 8 + 1 + 3 * 16 + bytes);
            assert_eq!(made, Ok((characters(&want), vec![])), "{rows:?}");
            let refused = write(&x, &rows, &cells, &ty, 5 * 8 + 3 * 16 + bytes);
            assert_eq!(refused, Err("memory".into()));
        }
    }

    #[test]
    fn a_factor_and_a_date_time_keep_their_levels_and_their_zone() {
        let x = factor(&[1, 2], ["a", "b"]);
        let fixed = FieldType::Factor {
            levels: ["a", "b"].map(Box::from).into(),
            ordered: false,
            missing: false,
        };
        let made = write(&x, &[0], &characters(&[Some("b")]), &fixed, 12);
        let want = (factor(&[2, 2], ["a", "b"]), vec!["stored_as_factor"]);
        assert_eq!(made, Ok(want));
        let open = FieldType::FactorOpen {
            ordered: false,
            missing: false,
        };
        let made = write(&x, &[0], &factor(&[1], ["b", "a"]), &open, 8);
        assert!(made.unwrap_err().contains("other levels"));
        let at = |zone: &str| {
            let zone = Some(zone.into());
            OwnedColumn::DateTime(DateTimeColumn::new(vec![0].into(), zone).unwrap())
        };
        let open = FieldType::PosixctOpen {
            round_to_microsecond: false,
        };
        let (x, y) = (at("Europe/Athens"), at("America/New_York"));
        assert_eq!(
            write(&x, &[0], &y, &open, 8),
            Err("/w zone_mismatch".into())
        );
        assert!(write(&x, &[0], &x, &open, 8).is_ok());
    }
}
