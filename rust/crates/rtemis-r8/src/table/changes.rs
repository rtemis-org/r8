//! What a call of a table function does to the columns of its table, for
//! `r8dry_run()`, where each column of the result comes from a column of the
//! table or is new: a selection, a drop, a rename, a change of names, a set,
//! a map, a summary, and a filter. A join and an unpivot describe their
//! results themselves ([`super::join::dry_run()`], [`super::reshape`]).
//!
//! spec: R8/io#a-dry-run-of-a-call

use crate::name_index::NameIndex;

pub mod text;

/// What a call does to a column of its table, or of its result.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Change {
    /// The result holds the column under its name, of its type, with its
    /// cells.
    Kept,
    /// The result holds the column's cells under another name, of its type.
    Renamed,
    /// The result holds the column under the name of a column that it comes
    /// from, of another type: its cells, or new ones.
    Retyped,
    /// The result holds new cells of the column, of its type.
    Replaced,
    /// The result does not hold the column.
    Dropped,
    /// A column of the result that the table lacks.
    Added,
}

impl Change {
    /// The change's name, as `R8::ChangedColumns` writes it: `"kept"`,
    /// `"renamed"`, `"retyped"`, `"replaced"`, `"dropped"`, or `"added"`.
    pub fn name(self) -> &'static str {
        match self {
            Change::Kept => "kept",
            Change::Renamed => "renamed",
            Change::Retyped => "retyped",
            Change::Replaced => "replaced",
            Change::Dropped => "dropped",
            Change::Added => "added",
        }
    }
}

/// A column of the result of a call.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ResultColumn<'r> {
    /// Its name.
    pub name: &'r str,
    /// The column of the table that it comes from, `None` for a new one.
    pub from: Option<&'r str>,
    /// Its type, as `r8columns()` writes it, `None` where it is unknown.
    pub ty: Option<&'r str>,
    /// Its cells are new.
    pub replaced: bool,
}

/// A column of the table, or a column that the result adds, and what the call
/// does to it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ChangedColumn {
    /// Its name in the table, `None` for a column added.
    pub column: Option<String>,
    /// Its name in the result, `None` for a column dropped.
    pub to: Option<String>,
    /// What the call does to it.
    pub change: Change,
    /// Its type in the table, `None` for a column added.
    pub ty: Option<String>,
    /// Its type in the result, `None` for a column dropped.
    pub ty_to: Option<String>,
}

/// What a call does to each column of its table, whose names are `names` and
/// whose types are `types`, and the columns that its result `result` adds,
/// after them. A column of the table goes to the first column of the result
/// that comes from it. A column whose cells the result replaces is replaced,
/// or retyped where its type changes; one that keeps its cells is renamed
/// where its name changes, retyped where its type changes, and kept
/// otherwise; and one that no column of the result comes from is dropped.
pub fn changes(
    names: &[&str],
    types: &[Option<&str>],
    result: &[ResultColumn<'_>],
) -> Vec<ChangedColumn> {
    // The first column of the result that comes from each column of the
    // table, by the name of the column it comes from.
    let from: Vec<&str> = result.iter().map(|c| c.from.unwrap_or_default()).collect();
    let index = NameIndex::new(result.len());
    let from_of = |name: &str| {
        index
            .find(name, |j| from[j])
            .first()
            .filter(|&j| result[j].from.is_some())
    };
    let mut out: Vec<ChangedColumn> = names
        .iter()
        .zip(types)
        .map(|(&name, &ty)| {
            let Some(j) = from_of(name) else {
                return ChangedColumn {
                    column: Some(name.to_string()),
                    to: None,
                    change: Change::Dropped,
                    ty: ty.map(str::to_string),
                    ty_to: None,
                };
            };
            let r = &result[j];
            let same_type = r.ty == ty;
            let change = match (r.replaced, same_type) {
                (true, true) => Change::Replaced,
                (true, false) => Change::Retyped,
                (false, _) if r.name != name => Change::Renamed,
                (false, false) => Change::Retyped,
                (false, true) => Change::Kept,
            };
            ChangedColumn {
                column: Some(name.to_string()),
                to: Some(r.name.to_string()),
                change,
                ty: ty.map(str::to_string),
                ty_to: r.ty.map(str::to_string),
            }
        })
        .collect();
    out.extend(
        result
            .iter()
            .filter(|c| c.from.is_none())
            .map(|c| ChangedColumn {
                column: None,
                to: Some(c.name.to_string()),
                change: Change::Added,
                ty: None,
                ty_to: c.ty.map(str::to_string),
            }),
    );
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    fn column<'r>(
        name: &'r str,
        from: Option<&'r str>,
        ty: &'r str,
        replaced: bool,
    ) -> ResultColumn<'r> {
        ResultColumn {
            name,
            from,
            ty: Some(ty),
            replaced,
        }
    }

    #[test]
    fn each_change_of_a_column() {
        let names = ["a", "b", "c", "d", "e", "f"];
        let types = [Some("double"); 6];
        let result = [
            column("a", Some("a"), "double", false),
            column("b2", Some("b"), "double", false),
            column("c", Some("c"), "integer", false),
            column("d", Some("d"), "double", true),
            column("e", Some("e"), "integer", true),
            column("g", None, "logical", true),
        ];
        let all = changes(&names, &types, &result);
        let got: Vec<&str> = all.iter().map(|c| c.change.name()).collect();
        let want = [
            "kept", "renamed", "retyped", "replaced", "retyped", "dropped", "added",
        ];
        assert_eq!(got, want);
        let all = changes(&names, &types, &result);
        assert_eq!(all[1].to.as_deref(), Some("b2"));
        assert_eq!(all[5].to, None);
        assert_eq!(all[6].column, None);
        assert_eq!(all[6].ty_to.as_deref(), Some("logical"));
    }

    #[test]
    fn a_column_goes_to_the_first_column_that_comes_from_it() {
        let result = [
            column("x", Some("a"), "double", false),
            column("a", Some("a"), "double", false),
        ];
        let out = changes(&["a"], &[Some("double")], &result);
        assert_eq!(out[0].change, Change::Renamed);
        assert_eq!(out[0].to.as_deref(), Some("x"));
    }

    #[test]
    fn many_columns() {
        let names: Vec<String> = (0..5000).map(|i| format!("m{i}")).collect();
        let names: Vec<&str> = names.iter().map(String::as_str).collect();
        let types = vec![Some("double"); names.len()];
        let result: Vec<ResultColumn<'_>> = names
            .iter()
            .skip(1)
            .map(|&n| column(n, Some(n), "double", false))
            .collect();
        let out = changes(&names, &types, &result);
        assert_eq!(out[0].change, Change::Dropped);
        assert!(out[1..].iter().all(|c| c.change == Change::Kept));
    }
}
