//! The table that a bind of tables by rows gives over the tables that the core
//! owns.

use std::borrow::Cow;
use std::sync::Arc;

use super::call::{Notes, Settings};
use super::host::{NEW, NewColumn, TEXTS};
use super::pools::{Pools, pools};
use super::table::share_levels;
use super::{
    ConvertOptions, Error, OwnedColumn, OwnedView, Table, TableError, TextBuilder, TextColumn,
};
use crate::access::{HostZone, MISSING_CODE, column_type, infer_column_type};
use crate::diagnostic::bind::Fit;
use crate::diagnostic::tables::TableRefusal;
use crate::diagnostic::{Object, Received};
use crate::ir::TableDef;
use crate::memory::{MemoryRefusal, try_with_capacity};
use crate::metadata::TableMetadata;
use crate::name::QualifiedName;
use crate::table::bind::{CombinedLevels, bind_refusal, combined_levels, map_codes};
use crate::table::gather::{CELLS_FOR_THREADS, beside_host};
use crate::table::join::MAX_ROWS;
use crate::table_type::Beside;

/// A column of the result to write: its position, the column of each table, in
/// order, and the combined levels where the tables' levels differ.
struct Job<'a> {
    at: usize,
    parts: Vec<&'a OwnedColumn>,
    combined: Option<CombinedLevels>,
    made: Option<Result<OwnedColumn, MemoryRefusal>>,
}

impl Table {
    /// `(tables, settings) -> (table, notes)`: the rows of `tables`, one table after
    /// another, a table of the type, the names, and the metadata of the first. The
    /// columns of an unordered open factor whose levels differ take the combined
    /// levels ([`combined_levels()`]). One table gives a table that shares its
    /// columns.
    ///
    /// The refusals: no table (`value_problems_argument`); tables that do not bind;
    /// a value of a `unique` column that two tables hold (`value_problems`), found
    /// before another column is written; and the memory of the columns. Each table
    /// is valid, and a `unique` column is the one constraint that valid tables can
    /// break together, so that the other columns and the rules are not checked
    /// again.
    pub fn bind(tables: &[&Table], settings: &Settings) -> Result<(Table, Notes), Error> {
        let Some(first) = tables.first() else {
            let none = "`tables` must hold at least one table, not none";
            return Err(TableError::Parts(none.into()).into());
        };
        first.done("R8::bind", first.bound(tables, settings))
    }

    /// The result of [`Table::bind()`] of `tables`, of which the table is the first.
    fn bound(&self, tables: &[&Table], settings: &Settings) -> Result<(Table, Notes), TableError> {
        let first = self;
        for (k, t) in tables.iter().enumerate() {
            let beside = Beside::First(k + 1);
            first.table_type().same(t.table_type(), beside)?;
        }
        let combine = checked_bind(tables, first.def()).map_err(|mut r| {
            if let TableRefusal::BindType { k, fit, .. } = &mut *r {
                *fit = Some(fit_of(first, tables[*k as usize - 1], *k, settings));
            }
            TableError::Refused(r)
        })?;
        if tables.len() == 1 {
            return Ok((first.clone(), Notes::default()));
        }
        let rows = tables.iter().map(|t| t.rows()).sum();
        let mut jobs: Vec<Job<'_>> = (0..first.columns().len())
            .map(|at| Job {
                at,
                parts: tables.iter().map(|t| &t.columns()[at]).collect(),
                combined: None,
                made: None,
            })
            .collect();
        for i in combine {
            let levels: Vec<_> = tables.iter().map(|t| levels(&t.columns()[i])).collect();
            jobs[i].combined = Some(combined_levels(&levels, MISSING_CODE));
        }
        let at = first.unique();
        let mut is_unique = vec![false; jobs.len()];
        at.iter().for_each(|&i| is_unique[i] = true);
        let (keys, others): (Vec<_>, Vec<_>) = jobs.into_iter().partition(|j| is_unique[j.at]);
        let mut made = written(keys, rows, settings.threads)?;
        let cell = |i: &usize| {
            made.binary_search_by_key(i, |m| m.0)
                .map(|k| made[k].1.clone())
        };
        let cells = at.iter().map(cell).collect::<Result<Vec<_>, _>>();
        let cells = cells.expect("each unique column is written");
        let why = first.check_unique(&at, &cells)?;
        made.extend(written(others, rows, settings.threads)?);
        made.sort_unstable_by_key(|m| m.0);
        let mut columns = made.into_iter().map(|m| m.1).collect::<Vec<_>>();
        share_levels(&mut columns);
        Ok((first.with_rows(rows, columns, why), Notes::default()))
    }
}

/// How `first` and the value `k`, `later`, of another type, come to one type: by a
/// conversion that the core makes, of the later to the type of the first or of the first
/// to that of the later, and the columns in which they differ.
fn fit_of(first: &Table, later: &Table, k: u64, settings: &Settings) -> Fit {
    let converts = |x: &Table, to: &Table| {
        let made = x.convert(to.table_type(), &ConvertOptions::default(), settings);
        made.is_ok()
    };
    let place = match () {
        () if converts(later, first) => Some((k, first)),
        () if converts(first, later) => Some((1, later)),
        () => None,
    };
    let type_of = |x: &Table, name: &str| {
        let i = x.names().find(name).first()?;
        let def = x.def().columns.iter().find(|c| c.name.as_str() == name);
        let cells = OwnedView::of_column(&x.columns()[i]);
        let ty = column_type(x.metadata(), i, name, def.map(|c| &c.ty), cells, cells);
        ty.ok().map(Cow::into_owned)
    };
    let lacks = |n: &&str| first.names().find(n).first().is_none();
    let names = first
        .names()
        .iter()
        .chain(later.names().iter().filter(lacks));
    let differs = names.filter(|n| type_of(first, n) != type_of(later, n));
    Fit {
        converts: place.map(|(k, to)| (k, to.type_name().to_string())),
        columns: differs.map(str::to_string).collect(),
    }
}

/// The columns of `jobs`, of `rows` rows, on `threads` threads, each with its
/// position.
fn written(
    mut jobs: Vec<Job<'_>>,
    rows: usize,
    threads: usize,
) -> Result<Vec<(usize, OwnedColumn)>, MemoryRefusal> {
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
    let made = |j: Job<'_>| Ok((j.at, j.made.expect("a column written")?));
    jobs.into_iter().map(made).collect()
}

/// The columns of `tables`, of the type `def`, whose levels a bind combines, or
/// its refusal.
fn checked_bind(
    tables: &[&Table],
    def: &TableDef,
) -> Result<Vec<usize>, Box<crate::diagnostic::tables::TableRefusal>> {
    let first = tables[0];
    let names: Vec<&str> = first.names().iter().collect();
    let column = |k: usize, i: usize| &tables[k].columns()[i];
    let type_name = |t: &Table| -> QualifiedName {
        let name = t.type_name();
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
            let columns: Vec<&TextColumn> = texts(parts).collect();
            let united = match pools(&columns, rows)? {
                Pools::One => Some(columns.iter().map(|&x| x.clone()).collect()),
                Pools::United(made) => Some(made),
                Pools::Apart => None,
            };
            if let Some(united) = united {
                let mut codes = try_with_capacity(rows, NEW)?;
                for x in &united {
                    codes.extend_from_slice(x.codes().expect("a column of codes"));
                }
                return Ok(OwnedColumn::Character(united[0].with_codes(codes)));
            }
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
    use crate::ir::json::test_support::from_value;
    use crate::ir::{DoubleType, FieldType, TableDef};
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
    fn visits(ids: &[i32], notes: &[Option<&str>], codes: &[i32], levels: &[&str]) -> Table {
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

    fn bind(tables: &[&Table]) -> Result<Table, Error> {
        bind_on(tables, 1)
    }

    fn bind_on(tables: &[&Table], threads: usize) -> Result<Table, Error> {
        let settings = Settings {
            threads,
            ..Settings::default()
        };
        Table::bind(tables, &settings).map(|made| made.0)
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
        let joined = bind(&[&x, &y.slice(1..3)]).unwrap();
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
            let made = bind_on(&parts, threads);
            assert!(
                made.unwrap().columns() == whole.columns(),
                "{threads} threads"
            );
        }
    }

    #[test]
    fn one_table_shares_its_columns() {
        let x = visits(&[1], &[None], &[1], &["a"]);
        let made = bind(&[&x]).unwrap();
        let ids = |t: &Table| t.columns()[0].i32_slice().unwrap().as_ptr();
        assert_eq!(ids(&made), ids(&x));
    }

    #[test]
    fn a_bind_refuses_no_table_a_repeated_cell_and_another_type() {
        let x = visits(&[1, 2], &[None, Some("four")], &[1, 1], &["a"]);
        let y = visits(&[2], &[Some("n")], &[1], &["a"]);
        match bind(&[&x, &y]).map_err(TableError::from) {
            Err(TableError::Invalid(e)) => {
                assert_eq!((e[0].code, &*e[0].path), ("not_unique", "/id/2"));
            }
            other => panic!("{other:?}"),
        }
        assert!(matches!(bind(&[]).unwrap_err().why(), TableError::Parts(_)));
        let columns = y.columns().to_vec();
        let (names, meta) = (y.names().clone(), y.metadata().clone());
        let y = made("t::Other", &docs(), 1, names, columns, meta);
        match bind(&[&x, &y.unwrap()]).map_err(TableError::from) {
            Err(TableError::Refused(r)) => assert_eq!(r.code(), "bind_type"),
            other => panic!("{other:?}"),
        }
    }

    /// A table under another declaration of the type is held to the declaration of
    /// the first, whose range its cells may break.
    #[test]
    fn a_table_of_another_declaration_is_refused() {
        let x = visits(&[1], &[None], &[1], &["a"]);
        let mut changed = def();
        let narrow = DoubleType {
            upper: Some(crate::ir::Bound {
                value: 1.0,
                exclusive: false,
            }),
            ..Default::default()
        };
        changed.columns[1].field.ty = FieldType::Double(narrow);
        let other = snapshot([changed]);
        let (names, meta) = (x.names().clone(), x.metadata().clone());
        let y = made("t::Visit", &other, 1, names, x.columns().to_vec(), meta).unwrap();
        let made = Table::bind(&[&x, &y], &Settings::default());
        assert!(
            matches!(made.as_ref().map_err(Error::why), Err(TableError::Other(_))),
            "{made:?}"
        );
    }
}
