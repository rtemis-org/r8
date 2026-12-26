//! The rows and the columns of a table of the core that a call keeps: a take, a
//! filter, a selection, a drop, and a sort.

use std::borrow::Cow;

use super::assign::not_computed;
use super::call::{Notes, Settings};
use super::host::gathered;
use super::results::{checked, table};
use super::{ColumnNames, Error, OwnedColumn, OwnedView, Table, TableError};
use crate::diagnostic::tables::{IndexRefusal, Part};
use crate::diagnostic::{Object, Received};
use crate::index::{IndexFault, positions_found};
use crate::ir::{ColumnDef, Logic};
use crate::memory::{Budget, MemoryLimit, MemoryRefusal};
use crate::rules::key_cells::key_columns;
use crate::rules::{ChosenFor, NotChosen, choose_rows};
use crate::table::extract::{ExtractCall, Extracted, Rows, extract, kept_columns};
use crate::table::gather::{GatherColumn, GatherPositions};
use crate::table::join::MAX_ROWS;
use crate::table::sort::{directions, order_rows};
use crate::validate::ERROR_LIMIT;

/// The positions among `names` of the columns that the argument `argument` names,
/// each once.
pub(super) fn columns_at(
    names: &ColumnNames,
    asked: &[&str],
    argument: &str,
) -> Result<Vec<usize>, TableError> {
    let found: Vec<_> = asked.iter().map(|n| Some(names.find(n))).collect();
    let at = positions_found(&found, names.len(), |k| asked[k].to_string());
    let at = at.map_err(|fault| {
        TableError::Index(Box::new(IndexRefusal {
            argument: argument.to_string(),
            part: Part::Column,
            count: names.len() as u64,
            fault,
            index: Received::elements(Object::Text, asked.len() as u64),
            names: names.iter().map(str::to_string).collect(),
            one: false,
        }))
    })?;
    Ok(at.into_iter().map(|i| i as usize).collect())
}

impl Table {
    /// `(table, rows) -> (table, notes)`: the rows at `rows`, positions from 0, in
    /// that order, of the type and with the metadata of the table. A row may repeat
    /// where that repeats no value of a `unique` column.
    ///
    /// The refusals: a row that the table lacks; a repeated value of a `unique`
    /// column, at its row of the result (`value_problems`), found before another
    /// column is copied; and the memory of the columns.
    pub fn take(&self, rows: &[u32], settings: &Settings) -> Result<(Table, Notes), Error> {
        self.done("R8::take", self.rows_at(rows, settings))
    }

    /// The result of [`Table::take()`].
    fn rows_at(&self, rows: &[u32], settings: &Settings) -> Result<(Table, Notes), TableError> {
        self.has_rows(rows)?;
        self.rows_of(Rows::At(rows), ExtractCall::Index, settings)
    }

    /// `(table, rows, columns) -> (table, notes)`: the rows at `rows`, as
    /// [`Table::take()`] gives them, of the columns named, as
    /// [`Table::select()`] gives them. Only these columns are copied.
    ///
    /// The refusals are those of both, the columns' first. A row may repeat where
    /// that repeats no value of a column of the result that the type of the table
    /// declares `unique`, also where the result is a raven; a selection and a take
    /// of its result check such a raven for no `unique` column.
    pub fn index(
        &self,
        rows: &[u32],
        columns: &[&str],
        settings: &Settings,
    ) -> Result<(Table, Notes), Error> {
        self.done(
            ExtractCall::Index.function(),
            self.cells_at(rows, columns, settings),
        )
    }

    /// The result of [`Table::index()`].
    fn cells_at(
        &self,
        rows: &[u32],
        columns: &[&str],
        settings: &Settings,
    ) -> Result<(Table, Notes), TableError> {
        let columns = self.columns_at(columns, "columns")?;
        self.has_rows(rows)?;
        self.cells_of(&columns, rows, Rows::At(rows), ExtractCall::Index, settings)
    }

    /// `(table, rule) -> (table, notes)`: the rows where `rule` is true, in order,
    /// as `r8filter()` keeps them. A row where it is missing is left out. A result of
    /// every row shares the columns.
    ///
    /// The notes hold the aggregates of the rule whose value is missing, or the
    /// count of the rows left out because the rule is missing in them. The refusals: a
    /// rule that does not fit the columns, or that has no value in a row, and the
    /// memory of the columns.
    pub fn filter(&self, rule: &Logic, settings: &Settings) -> Result<(Table, Notes), Error> {
        self.done("R8::filter", self.filtered(rule, settings))
    }

    /// The result of [`Table::filter()`].
    fn filtered(&self, rule: &Logic, settings: &Settings) -> Result<(Table, Notes), TableError> {
        let (rows, chosen) = self.rows_chosen(rule, settings)?;
        let rows = match rows.len() == self.rows() {
            true => Rows::Every,
            false => Rows::Once(&rows),
        };
        let (made, notes) = self.rows_of(rows, ExtractCall::Filter, settings)?;
        let notes = Notes {
            rows_missing: chosen.rows_missing,
            ..notes
        };
        Ok((made, notes))
    }

    /// `(table, rule) -> (positions, notes)`: the positions, from 0 and in order, of the
    /// rows that [`Table::filter()`] keeps, with its notes and its refusals. No cell is
    /// copied.
    pub fn rows_where(
        &self,
        rule: &Logic,
        settings: &Settings,
    ) -> Result<(Vec<u32>, Notes), Error> {
        self.done(
            ExtractCall::Filter.function(),
            self.rows_chosen(rule, settings),
        )
    }

    /// The result of [`Table::rows_where()`].
    fn rows_chosen(
        &self,
        rule: &Logic,
        settings: &Settings,
    ) -> Result<(Vec<u32>, Notes), TableError> {
        let chosen = choose_rows(
            OwnedView::new(self),
            self.def(),
            rule,
            self.table_type(),
            settings.verbosity > 0,
        )
        .map_err(|why| match why {
            NotChosen::Memory(refused) => TableError::Memory(*refused),
            why => TableError::NotChosen(Box::new(why)),
        })?;
        let function = ExtractCall::Filter.function();
        let (rows, rows_missing) =
            chosen.into_parts(function, rule, ChosenFor::Result, self.rows() as u64);
        let notes = Notes {
            rows_missing,
            ..Notes::default()
        };
        Ok((rows, notes))
    }

    /// `(table, columns) -> (table, notes)`: the columns named, which the result
    /// shares: those that the type declares in declared order, then the others in the
    /// order asked. The result is of the type of the table, and a raven where it lacks
    /// a column that the type requires.
    ///
    /// The notes hold the rules that read a column left out, and the change of
    /// type. The refusal is that of a name that no column has or that `columns`
    /// repeats.
    pub fn select(&self, columns: &[&str], _settings: &Settings) -> Result<(Table, Notes), Error> {
        self.done("R8::select", self.selected(columns))
    }

    /// The result of [`Table::select()`].
    fn selected(&self, columns: &[&str]) -> Result<(Table, Notes), TableError> {
        let at = self.columns_at(columns, "columns")?;
        self.columns_of(&at, ExtractCall::Select)
    }

    /// `(table, columns) -> (table, notes)`: the table without the columns named, as
    /// [`Table::select()`] gives the others.
    pub fn drop(&self, columns: &[&str], _settings: &Settings) -> Result<(Table, Notes), Error> {
        self.done("R8::drop", self.without(columns))
    }

    /// The result of [`Table::drop()`].
    fn without(&self, columns: &[&str]) -> Result<(Table, Notes), TableError> {
        let at = self.columns_at(columns, "columns")?;
        let kept = kept_columns(&at, self.names().len());
        self.columns_of(&kept, ExtractCall::Drop)
    }

    /// `(table, by, descending) -> (table, notes)`: the rows in the order of the
    /// columns `by`, the first foremost, ascending, and descending in those that
    /// `descending` names. Rows of equal keys keep their order, and missing cells are
    /// last in both directions.
    ///
    /// The refusals: a name that no column has or that an argument repeats; a name
    /// of `descending` that `by` lacks; and the memory of the columns.
    pub fn sort(
        &self,
        by: &[&str],
        descending: &[&str],
        settings: &Settings,
    ) -> Result<(Table, Notes), Error> {
        self.done("R8::sort", self.sorted(by, descending, settings))
    }

    /// The result of [`Table::sort()`].
    fn sorted(
        &self,
        by: &[&str],
        descending: &[&str],
        settings: &Settings,
    ) -> Result<(Table, Notes), TableError> {
        let rows = self.rows_ordered(by, descending, settings)?;
        self.rows_of(Rows::Once(&rows), ExtractCall::Sort, settings)
    }

    /// `(table, by, descending) -> positions`: the positions, from 0, of the rows in the
    /// order that [`Table::sort()`] gives them, with its refusals. No cell is copied.
    pub fn row_order(
        &self,
        by: &[&str],
        descending: &[&str],
        settings: &Settings,
    ) -> Result<Vec<u32>, Error> {
        let rows = self.rows_ordered(by, descending, settings);
        rows.map_err(|why| why.of_call(ExtractCall::Sort.function(), self))
    }

    /// The result of [`Table::row_order()`].
    fn rows_ordered(
        &self,
        by: &[&str],
        descending: &[&str],
        settings: &Settings,
    ) -> Result<Vec<u32>, TableError> {
        self.columns_at(by, "by")?;
        self.columns_at(descending, "descending")?;
        let down = directions(by, descending).map_err(TableError::Refused)?;
        let keys = key_columns(OwnedView::new(self), self.def(), by);
        let keys = keys.map_err(|why| not_computed(&[], &[], why.into(), false))?;
        Ok(order_rows(&keys, &down, settings.threads)?)
    }

    /// The refusal of the first of `rows` that the table lacks.
    pub(super) fn has_rows(&self, rows: &[u32]) -> Result<(), TableError> {
        let count = self.rows();
        // The largest row, in the width of a row, so that the loop compiles to vectors.
        let last = rows.iter().fold(0, |last, &r| r.max(last));
        if rows.is_empty() || (last as usize) < count {
            return Ok(());
        }
        let absent = rows.iter().find(|&&r| r as usize >= count);
        let position = u64::from(*absent.expect("a row that the table lacks"));
        let fault = IndexFault::Absent { position };
        Err(TableError::Index(Box::new(IndexRefusal {
            argument: "rows".to_string(),
            part: Part::Row,
            count: count as u64,
            fault,
            index: Received::elements(Object::Number, rows.len() as u64),
            names: Vec::new(),
            one: false,
        })))
    }

    /// The positions of the columns that the argument `argument` names, each once.
    fn columns_at(&self, asked: &[&str], argument: &str) -> Result<Vec<usize>, TableError> {
        columns_at(self.names(), asked, argument)
    }

    /// The core's extract of the columns `columns` and the rows `rows`.
    fn extracted(&self, columns: &[usize], rows: Rows<'_>, call: ExtractCall) -> Extracted<'_> {
        let x = self;
        extract(
            self.def(),
            x.type_name(),
            self.table_type(),
            x.metadata(),
            &|name| x.names().find(name).first(),
            &|i| Cow::Borrowed(x.names().get(i)),
            columns,
            rows,
            call,
        )
        .expect("a table type finds `R8::Raven`")
    }

    /// The columns at `columns`, which the result shares, with its notes.
    fn columns_of(
        &self,
        columns: &[usize],
        call: ExtractCall,
    ) -> Result<(Table, Notes), TableError> {
        let x = self;
        let e = self.extracted(columns, Rows::Every, call);
        let notes = Notes {
            rules_dropped: e.rules_dropped,
            type_changed: e.type_changed,
            ..Notes::default()
        };
        if e.keeps_columns {
            return Ok((x.clone(), notes));
        }
        let kept = e.columns.iter().map(|&i| x.columns()[i].clone()).collect();
        let names = e.columns.iter().map(|&i| x.names().get(i));
        let like = e.keeps_type.then_some(self);
        Ok((
            table(like, x.rows(), names, kept, e.meta.into_owned()),
            notes,
        ))
    }

    /// The rows `rows` of every column, each of a row of the table.
    fn rows_of(
        &self,
        rows: Rows<'_>,
        call: ExtractCall,
        settings: &Settings,
    ) -> Result<(Table, Notes), TableError> {
        let x = self;
        let at = match rows {
            Rows::Every => return Ok((x.clone(), Notes::default())),
            Rows::At(at) | Rows::Once(at) => at,
        };
        let every: Vec<usize> = (0..x.columns().len()).collect();
        self.cells_of(&every, at, rows, call, settings)
    }

    /// The rows `rows`, at the positions `at`, of the columns at `columns`, with the
    /// notes of the columns.
    fn cells_of(
        &self,
        columns: &[usize],
        at: &[u32],
        rows: Rows<'_>,
        call: ExtractCall,
        settings: &Settings,
    ) -> Result<(Table, Notes), TableError> {
        if at.len() as u64 > MAX_ROWS {
            let n = at.len();
            return Err(TableError::Parts(format!(
                "{n} rows, more than the {MAX_ROWS} of a table"
            )));
        }
        let x = self;
        let e = self.extracted(columns, rows, call);
        if e.checks_unique {
            // A repeated row repeats its cells, which only missing ones may do.
            let mut kept = vec![false; x.columns().len()];
            e.columns.iter().for_each(|&i| kept[i] = true);
            let (columns, unique) = self.unique();
            let held = columns.into_iter().zip(unique).filter(|(i, _)| kept[*i]);
            let (columns, unique): (Vec<_>, Vec<_>) =
                held.map(|(i, c)| (&x.columns()[i], c)).unzip();
            check_unique(&taken(columns.into_iter(), at, settings.threads)?, &unique)?;
        }
        let cells = e.columns.iter().map(|&i| &x.columns()[i]);
        let cells = taken(cells, at, settings.threads)?;
        let notes = Notes {
            rules_dropped: e.rules_dropped,
            type_changed: e.type_changed,
            ..Notes::default()
        };
        if e.keeps_columns {
            return Ok((self.with_rows(at.len(), cells), notes));
        }
        let names = e.columns.iter().map(|&i| x.names().get(i));
        let like = e.keeps_type.then_some(self);
        let made = table(like, at.len(), names, cells, e.meta.into_owned());
        Ok((made, notes))
    }

    /// The positions and the declarations of the `unique` columns of the table.
    pub(super) fn unique(&self) -> (Vec<usize>, Vec<&ColumnDef>) {
        let names = self.names();
        let unique = self.def().columns.iter().filter(|c| c.unique);
        unique
            .filter_map(|c| Some((names.find(c.name.as_str()).first()?, c)))
            .unzip()
    }
}

/// The first problems of the cells `cells`, those of a result of rows of valid
/// tables, under the declarations `unique` of their columns: a repeated value is the
/// one that such rows can have.
pub(super) fn check_unique(cells: &[OwnedColumn], unique: &[&ColumnDef]) -> Result<(), TableError> {
    let mut errors = Vec::new();
    for (x, c) in cells.iter().zip(unique) {
        match checked(x, c.name.as_str(), &c.ty, true, c.sensitive) {
            Ok(_) => {}
            Err(TableError::Invalid(e)) => errors.extend(e),
            Err(other) => return Err(other),
        }
    }
    errors.truncate(ERROR_LIMIT);
    match errors.is_empty() {
        true => Ok(()),
        false => Err(TableError::Invalid(errors)),
    }
}

impl OwnedColumn {
    /// `(column, rows) -> column`: the cells at `rows`, positions from 0, in that order,
    /// or the refusal of their memory.
    ///
    /// # Panics
    ///
    /// Panics where a position lies outside the column.
    pub fn take(&self, rows: &[u32]) -> Result<OwnedColumn, Error> {
        let n = self.len();
        assert!(rows.iter().all(|&i| (i as usize) < n), "a position");
        let mut taken = taken(std::iter::once(self), rows, 1)?;
        Ok(taken.pop().expect("one column"))
    }
}

/// The cells of `columns` at `rows`, each a row of them, on `threads` threads. The
/// setting `memory_limit` covers no extract, so the refusal is the allocator's.
pub(super) fn taken<'a>(
    columns: impl Iterator<Item = &'a OwnedColumn>,
    rows: &[u32],
    threads: usize,
) -> Result<Vec<OwnedColumn>, MemoryRefusal> {
    let column = |from| GatherColumn {
        from,
        positions: GatherPositions::Rows(rows),
        fill: None,
    };
    let columns: Vec<_> = columns.map(column).collect();
    // The function names a refusal of a limit, and there is none.
    let budget = Budget::new("R8::filter", MemoryLimit::Unlimited);
    gathered(&columns, &budget, threads)
}

#[cfg(test)]
mod tests;
