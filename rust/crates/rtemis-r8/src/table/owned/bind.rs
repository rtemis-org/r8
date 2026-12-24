//! The table that a bind of tables by rows gives over the tables that the core
//! owns.

use std::sync::Arc;

use super::host::{NEW, NewColumn, TEXTS, new_bytes};
use super::results::store_declared;
use super::table::share_levels;
use super::{OwnedColumn, OwnedTable, OwnedView, TableError, TextBuilder, TextColumn, TypedTable};
use crate::access::{HostZone, MISSING_CODE, infer_column_type};
use crate::diagnostic::{Object, Received};
use crate::ir::TableDef;
use crate::memory::{Budget, MemoryRefusal, try_with_capacity};
use crate::metadata::TableMetadata;
use crate::name::QualifiedName;
use crate::problem::Syntax;
use crate::table::bind::{CombinedLevels, bind_refusal, combined_levels, map_codes};
use crate::table::gather::{CELLS_FOR_THREADS, beside_host};
use crate::table::join::MAX_ROWS;

/// A column of the result to write: the column of each table, in order, and the
/// combined levels where the tables' levels differ.
struct Job<'a> {
    parts: Vec<&'a OwnedColumn>,
    combined: Option<CombinedLevels>,
    made: Option<Result<OwnedColumn, MemoryRefusal>>,
}

impl OwnedTable {
    /// The rows of `tables`, one table after another, on `threads` threads: a
    /// table of the type, the names, and the metadata of the first. The columns of an unordered open factor whose levels
    /// differ take the combined levels ([`combined_levels()`]). One table gives
    /// a table that shares its columns.
    ///
    /// The refusals: tables that do not bind ([`bind_refusal()`], which writes
    /// the types and the rules that differ in `syntax`); the memory of the new
    /// columns, which `budget` admits; and a cell of a unique column that two
    /// tables hold. Each table is valid, and a unique column is the one
    /// constraint that valid tables can break together, so the other columns
    /// and the rules are not checked again.
    ///
    /// # Panics
    ///
    /// Panics where `tables` holds no table.
    pub fn from_bind(
        tables: &[TypedTable<'_>],
        budget: &Budget<'_>,
        threads: usize,
        syntax: &dyn Syntax,
    ) -> Result<OwnedTable, TableError> {
        let typed = *tables.first().expect("a table to bind");
        let (first, def) = (typed.table, typed.def);
        let tables: Vec<&OwnedTable> = tables.iter().map(|t| t.table).collect();
        let tables = &tables[..];
        let combine = checked_bind(tables, def, syntax).map_err(TableError::Refused)?;
        if tables.len() == 1 {
            return Ok(first.clone().with_type(typed.of()));
        }
        let rows = tables.iter().map(|t| t.rows()).sum();
        let (mut bytes, mut text_bytes) = (0, 0);
        let mut jobs = Vec::with_capacity(first.columns().len());
        for (i, column) in first.columns().iter().enumerate() {
            let parts: Vec<_> = tables.iter().map(|t| &t.columns()[i]).collect();
            bytes += new_bytes(column, rows);
            if let OwnedColumn::Character(_) = column {
                text_bytes += texts(&parts).map(TextColumn::text_bytes).sum::<u64>();
            }
            jobs.push(Job {
                parts,
                combined: None,
                made: None,
            });
        }
        for i in combine {
            let levels: Vec<_> = tables.iter().map(|t| levels(&t.columns()[i])).collect();
            jobs[i].combined = Some(combined_levels(&levels, MISSING_CODE));
        }
        budget.admit(NEW, bytes)?;
        budget.holding(NEW, bytes).admit(TEXTS, text_bytes)?;
        let cells = rows.saturating_mul(jobs.len());
        let work = |jobs: &mut [Job<'_>]| {
            for job in jobs {
                job.made = Some(bound(&job.parts, job.combined.as_ref(), rows));
            }
        };
        beside_host(
            &mut jobs,
            cells,
            false,
            threads,
            CELLS_FOR_THREADS,
            work,
            None,
            || {},
        );
        let made = jobs.into_iter().map(|j| j.made.expect("a column written"));
        let mut columns = made.collect::<Result<Vec<_>, _>>()?;
        share_levels(&mut columns);
        let names = first.names();
        let unique = def.columns.iter().filter(|c| c.unique);
        let unique: Vec<_> = unique
            .filter_map(|c| Some((names.find(c.name.as_str()).first()?, c)))
            .collect();
        store_declared(&mut columns, &unique, budget)?;
        Ok(typed.with_rows(rows, columns))
    }
}

/// The columns of `tables`, of the type `def`, whose levels a bind combines, or
/// its refusal.
fn checked_bind(
    tables: &[&OwnedTable],
    def: &TableDef,
    syntax: &dyn Syntax,
) -> Result<Vec<usize>, Box<crate::diagnostic::tables::TableRefusal>> {
    let first = tables[0];
    let names: Vec<&str> = first.names().iter().collect();
    let column = |k: usize, i: usize| &tables[k].columns()[i];
    let type_name = |t: &OwnedTable| -> QualifiedName {
        let name = t.type_name().expect("the type of a table to bind");
        name.clone()
    };
    let types: Vec<QualifiedName> = tables.iter().map(|t| type_name(t)).collect();
    let metadata = tables.iter().map(|t| &**t.metadata());
    let values: Vec<(&QualifiedName, &TableMetadata)> = types.iter().zip(metadata).collect();
    bind_refusal(
        def,
        &values,
        &names,
        |k, i| match i {
            None => {
                let x = tables[k].names();
                Arc::ptr_eq(x, first.names()) || x.iter().eq(first.names().iter())
            }
            Some(i) => column(k, i).kind() == column(0, i).kind(),
        },
        |k, i| match (column(k, i), column(0, i)) {
            (OwnedColumn::Factor(x), OwnedColumn::Factor(y)) => {
                Arc::ptr_eq(x.levels(), y.levels()) || x.levels() == y.levels()
            }
            _ => true,
        },
        |k, i| levels(column(k, i)),
        |k, i| match column(k, i) {
            OwnedColumn::DateTime(x) => Some(match x.zone() {
                Some(zone) => HostZone::Named(zone.into()),
                None => HostZone::Unset,
            }),
            _ => None,
        },
        |k, i| {
            let cells = OwnedView::of_column(column(k, i));
            infer_column_type(OwnedView::new(tables[k]), names[i], cells)
        },
        |k| Received {
            class: Some(types[k].to_string()),
            rows: Some(tables[k].rows() as u64),
            columns: Some(tables[k].columns().len() as u64),
            ..Received::of(Object::Value)
        },
        |k| tables[k].rows() as u64,
        MAX_ROWS,
        syntax,
    )
}

/// The levels of `column` as the check of a bind reads them, none for a column
/// of another kind than a factor.
fn levels(column: &OwnedColumn) -> Vec<Option<String>> {
    match column {
        OwnedColumn::Factor(x) => x.levels().iter().map(|l| Some(l.to_string())).collect(),
        _ => Vec::new(),
    }
}

/// The texts of `parts`, columns of texts.
fn texts<'a>(parts: &'a [&OwnedColumn]) -> impl Iterator<Item = &'a TextColumn> {
    parts.iter().filter_map(|c| match c {
        OwnedColumn::Character(x) => Some(x),
        _ => None,
    })
}

/// The cells of `parts`, columns of one kind, one column after another, `rows`
/// in all, with the zone and the levels of the first, or the levels `combined`,
/// to which each part's codes are mapped.
fn bound(
    parts: &[&OwnedColumn],
    combined: Option<&CombinedLevels>,
    rows: usize,
) -> Result<OwnedColumn, MemoryRefusal> {
    fn joined<'a, T: Copy + 'a>(
        parts: &[&'a OwnedColumn],
        rows: usize,
        cells: impl Fn(&'a OwnedColumn) -> Option<&'a [T]>,
    ) -> Result<Vec<T>, MemoryRefusal> {
        let mut out = try_with_capacity(rows, NEW)?;
        for part in parts {
            out.extend_from_slice(cells(part).expect("columns of one kind"));
        }
        Ok(out)
    }
    let first = parts[0];
    let cells = match first {
        OwnedColumn::Character(_) => {
            let mut out = TextBuilder::with_capacity(rows, NEW)?;
            out.reserve_bytes(texts(parts).map(TextColumn::text_bytes).sum(), TEXTS)?;
            texts(parts).for_each(|x| out.append(x));
            NewColumn::Texts(out.finish()?)
        }
        OwnedColumn::Double(_) => NewColumn::Doubles(joined(parts, rows, OwnedColumn::f64_slice)?),
        OwnedColumn::DateTime(_) | OwnedColumn::CivilDatetime(_) => {
            NewColumn::Integers64(joined(parts, rows, OwnedColumn::i64_slice)?)
        }
        _ => {
            let mut codes = joined(parts, rows, OwnedColumn::i32_slice)?;
            let mut at = 0;
            for (k, part) in parts.iter().enumerate() {
                let to = at..at + part.len();
                at = to.end;
                if let Some(map) = combined.and_then(|c| c.maps[k].as_deref()) {
                    let from = part.i32_slice().expect("the codes of a factor");
                    map_codes(from, &mut codes[to], map, MISSING_CODE);
                }
            }
            NewColumn::Integers(codes)
        }
    };
    let levels = combined.map(|c| c.levels.iter().map(|l| Box::from(l.as_str())).collect());
    Ok(first.completed(cells, levels))
}

#[cfg(test)]
mod tests {
    use serde_json::json;

    use super::*;
    use crate::compiled::Snapshot;
    use crate::diagnostic::Refusal;
    use crate::ir::TableDef;
    use crate::ir::json::test_support::from_value;
    use crate::memory::MemoryLimit;
    use crate::problem::RSyntax;
    use crate::rules::NoLookup;
    use crate::table::owned::test_support::{made, snapshot};
    use crate::table::owned::{ArcSlice, ColumnNames, FactorColumn};

    fn def() -> TableDef {
        let def = json!({"name": "Visit", "version": 1, "columns": [
            {"name": "id", "type": {"kind": "integer"}, "unique": true},
            {"name": "w", "type": {"kind": "double"}},
            {"name": "note", "type": {"kind": "option", "inner": {"kind": "character"}}},
            {"name": "arm", "type": {"kind": "factor_open"}},
        ]});
        from_value(def, &NoLookup).expect("a table type")
    }

    /// The visits `ids`, each of the note and of the arm at its place.
    fn visits(ids: &[i32], notes: &[Option<&str>], codes: &[i32], levels: &[&str]) -> OwnedTable {
        let codes = ArcSlice::from(codes.to_vec());
        let levels = levels.iter().map(|&l| Box::from(l)).collect();
        let weights: Vec<f64> = ids.iter().map(|&i| f64::from(i) / 2.0).collect();
        let columns = vec![
            OwnedColumn::Integer(ids.to_vec().into()),
            OwnedColumn::Double(weights.into()),
            OwnedColumn::Character(notes.iter().copied().collect()),
            OwnedColumn::Factor(FactorColumn::new(codes, levels, false).unwrap()),
        ];
        let names = Arc::new(ColumnNames::from_iter(["id", "w", "note", "arm"]));
        let meta = Arc::new(TableMetadata::empty(4));
        made("t::Visit", &docs(), ids.len(), names, columns, meta).unwrap()
    }

    fn docs() -> Snapshot {
        let other = TableDef {
            name: crate::name::Name::new("Other").unwrap(),
            ..def()
        };
        snapshot([def(), other])
    }

    fn bind(tables: &[&OwnedTable], limit: MemoryLimit) -> Result<OwnedTable, TableError> {
        bind_on(tables, limit, 1)
    }

    fn bind_on(
        tables: &[&OwnedTable],
        limit: MemoryLimit,
        threads: usize,
    ) -> Result<OwnedTable, TableError> {
        let (docs, budget) = (docs(), Budget::new("R8::bind", limit));
        let typed = tables.iter().map(|t| TypedTable::new(t, &docs, &RSyntax));
        let typed = typed.collect::<Result<Vec<_>, _>>()?;
        OwnedTable::from_bind(&typed, &budget, threads, &RSyntax)
    }

    #[test]
    fn a_bind_joins_the_cells_and_combines_the_levels() {
        let x = visits(&[1, 2], &[Some("é"), None], &[1, 2], &["b", "a"]);
        let y = visits(
            &[3, 4, 5],
            &[None, Some(""), Some("z")],
            &[1, 2, 1],
            &["c", "b"],
        );
        let joined = bind(&[&x, &y.slice(1..3)], MemoryLimit::Unlimited).unwrap();
        let notes = [Some("é"), None, Some(""), Some("z")];
        let want = visits(&[1, 2, 4, 5], &notes, &[1, 2, 1, 3], &["b", "a", "c"]);
        assert_eq!(joined.columns(), want.columns());
        assert_eq!((joined.rows(), joined.type_name()), (4, x.type_name()));
    }

    #[test]
    fn a_bind_on_threads_gives_the_cells_of_one_thread() {
        let n = CELLS_FOR_THREADS as i32;
        let ids: Vec<i32> = (0..n).collect();
        let notes: Vec<_> = ids.iter().map(|i| (i % 3 > 0).then_some("né")).collect();
        let codes: Vec<i32> = ids.iter().map(|i| 1 + i % 2).collect();
        let whole = visits(&ids, &notes, &codes, &["a", "b"]);
        let (at, end) = (n as usize / 3, n as usize);
        let parts = [
            &whole.slice(0..at),
            &whole.slice(at..at),
            &whole.slice(at..end),
        ];
        for threads in [1, 3] {
            let made = bind_on(&parts, MemoryLimit::Unlimited, threads);
            assert!(
                made.unwrap().columns() == whole.columns(),
                "{threads} threads"
            );
        }
    }

    #[test]
    fn one_table_shares_its_columns() {
        let x = visits(&[1], &[None], &[1], &["a"]);
        let made = bind(&[&x], MemoryLimit::Bytes(0)).unwrap();
        let ids = |t: &OwnedTable| t.columns()[0].i32_slice().unwrap().as_ptr();
        assert_eq!(ids(&made), ids(&x));
    }

    #[test]
    fn a_bind_refuses_a_repeated_cell_its_memory_and_another_type() {
        let x = visits(&[1, 2], &[None, Some("four")], &[1, 1], &["a"]);
        let y = visits(&[2], &[Some("n")], &[1], &["a"]);
        match bind(&[&x, &y], MemoryLimit::Unlimited) {
            Err(TableError::Invalid(e)) => assert_eq!(e[0].code, "not_unique"),
            other => panic!("{other:?}"),
        }
        // 3 rows of 4 + 8 + 8 + 4 bytes, a byte of bits, and 5 of texts.
        let y = visits(&[3], &[Some("n")], &[1], &["a"]);
        assert!(bind(&[&x, &y], MemoryLimit::Bytes(78)).is_ok());
        for limit in [77, 72] {
            let made = bind(&[&x, &y], MemoryLimit::Bytes(limit));
            assert!(matches!(made, Err(TableError::Memory(_))), "{limit} bytes");
        }
        let columns = y.columns().to_vec();
        let (names, meta) = (y.names().clone(), y.metadata().clone());
        let y = made("t::Other", &docs(), 1, names, columns, meta);
        match bind(&[&x, &y.unwrap()], MemoryLimit::Unlimited) {
            Err(TableError::Refused(r)) => assert_eq!(r.code(), "bind_type"),
            other => panic!("{other:?}"),
        }
    }
}
