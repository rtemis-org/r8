//! The methods of a table of the core that set or rename the levels of a column by name.

use super::assign::{Assignment, Values};
use super::{
    ArcSlice, ConvertOptions, Error, FactorColumn, Notes, OwnedColumn, Settings, Table, TableError,
};
use crate::ir::FieldType;
use crate::table::facts::{StatementFault, unknown_column};
use crate::table::levels::{HeldCells, HeldColumn, LevelsCall, NotReleveled, relevel};
use crate::table::part::without_option;

impl Table {
    /// `(table, column, levels) -> (table, notes)`: the table whose column `column`, of
    /// texts or categorical, has exactly the levels `levels`, in their order. Each cell
    /// keeps its label.
    ///
    /// `None` for `levels` is refused, with the levels or the texts of the column and the
    /// call that states them. A level that cells hold and `levels` lacks is refused with
    /// the number of its cells (`levels_held`), and one that no cell holds is removed, which
    /// the notes state (`levels_removed`). The column keeps its description and its marks,
    /// and whether its levels are ordered.
    ///
    /// The refusals beside these: a column that the table lacks (`unknown_column`), that its
    /// type declares with its levels (`levels_declared`), or of another kind
    /// (`levels_column_type`); a level named twice; a rule that the result does not satisfy
    /// (`value_problems`); and the memory.
    pub fn set_levels(
        &self,
        column: &str,
        levels: Option<&[&str]>,
        settings: &Settings,
    ) -> Result<(Table, Notes), Error> {
        self.releveled(column, LevelsCall::Set(levels), settings)
    }

    /// `(table, column, names, names) -> (table, notes)`: the table with the levels `from`
    /// of the categorical column `column` named `to`, pair by pair, and each cell under the
    /// new name of its level.
    ///
    /// Levels of one new name become one level, at the earliest of their places. A new name
    /// that a level outside `from` has is refused (`levels_taken`), with the call that merges
    /// the two. The other refusals are those of [`Table::set_levels()`], a name of `from` that
    /// is no level (`levels_unknown`), and lists of two lengths (`levels_count`).
    ///
    /// ```
    /// use std::sync::Arc;
    /// use rtemis_r8::metadata::TableMetadata;
    /// use rtemis_r8::table::owned::{OwnedColumn, Settings, Table};
    ///
    /// let names = Arc::new(["arm"].into_iter().collect());
    /// let arm = OwnedColumn::Character([Some("P"), Some("pbo"), Some("H")].into_iter().collect());
    /// let x = Table::new(3, names, vec![arm], Arc::new(TableMetadata::empty(1)))?;
    /// let settings = Settings::default();
    /// let (x, _) = x.set_levels("arm", Some(&["P", "H", "pbo"]), &settings)?;
    /// let to = ["placebo", "placebo", "high"];
    /// let (x, _) = x.rename_levels("arm", &["P", "pbo", "H"], &to, &settings)?;
    /// let OwnedColumn::Factor(arm) = &x.columns()[0] else {
    ///     panic!("a categorical column");
    /// };
    /// assert_eq!(&*arm.levels()[0], "placebo");
    /// assert_eq!(arm.codes()[..], [1, 1, 2]);
    /// # Ok::<(), rtemis_r8::Error>(())
    /// ```
    pub fn rename_levels(
        &self,
        column: &str,
        from: &[&str],
        to: &[&str],
        settings: &Settings,
    ) -> Result<(Table, Notes), Error> {
        self.releveled(column, LevelsCall::Rename { from, to }, settings)
    }

    /// The result of `call` over the column `column`.
    fn releveled(
        &self,
        column: &str,
        call: LevelsCall<'_>,
        settings: &Settings,
    ) -> Result<(Table, Notes), Error> {
        let function = call.function();
        self.done(function, self.with_levels(column, call, settings))
    }

    fn with_levels(
        &self,
        name: &str,
        call: LevelsCall<'_>,
        settings: &Settings,
    ) -> Result<(Table, Notes), TableError> {
        let Some(at) = self.names().find(name).first() else {
            let names: Vec<&str> = self.names().iter().collect();
            return Err(StatementFault::Unknown(unknown_column(name, &names)).into());
        };
        let x = &self.columns()[at];
        let mut columns = self.def().columns.iter();
        let declared = columns.find(|c| c.name.as_str() == name);
        // A declaration of any levels leaves them to the table.
        let is_open = |ty: &FieldType| matches!(without_option(ty), FieldType::FactorOpen { .. });
        let type_name = self.type_name().to_string();
        let own: Vec<&str>;
        let text;
        let (cells, ordered) = match x {
            OwnedColumn::Factor(x) => {
                own = x.levels().iter().map(|l| &**l).collect();
                let (levels, codes) = (&own[..], &x.codes()[..]);
                (HeldCells::Codes { levels, codes }, x.is_ordered())
            }
            OwnedColumn::Character(x) => {
                text = |i| x.get(i);
                (HeldCells::Texts(x.len(), &text), false)
            }
            x => (HeldCells::Other(x.kind()), false),
        };
        let held = HeldColumn {
            name,
            cells,
            sensitive: self.metadata().is_sensitive(at) || declared.is_some_and(|c| c.sensitive),
            declared_by: declared.filter(|c| !is_open(&c.ty)).map(|_| &*type_name),
        };
        let made = relevel(&held, &call).map_err(|why| match why {
            NotReleveled::Refused(r) => TableError::Levels(r),
            NotReleveled::Memory(r) => TableError::Memory(r),
        })?;
        let codes = match (made.codes, x) {
            (None, OwnedColumn::Factor(x)) => x.codes().clone(),
            (codes, _) => ArcSlice::from(codes.unwrap_or_default()),
        };
        let new = FactorColumn::new(codes, made.levels.into(), ordered);
        let new = OwnedColumn::Factor(new.map_err(TableError::Parts)?);
        // The column admits missing cells, or any levels, as its type did before the call.
        let ty = match self.metadata().stored_type(at) {
            Some(ty) if is_open(ty) => Some(ty.clone()),
            Some(ty) if !ty.admits_missing() => {
                (new.stored_type()).map(|new| new.split_missing().0.into_owned())
            }
            _ => new.stored_type(),
        };
        let assignment = Assignment {
            column: name,
            values: Values::Converted(&new),
            ty: ty.as_ref().filter(|_| declared.is_none()),
        };
        let options = ConvertOptions::default();
        let (x, mut notes) = self.assigned(&[assignment], &[], &[], &options, settings)?;
        if notes.facts_dropped.function.is_some() {
            notes.facts_dropped.function = Some(call.function().to_string());
        }
        notes.levels_removed = made.removed;
        Ok((x, notes))
    }
}

#[cfg(test)]
mod tests;
