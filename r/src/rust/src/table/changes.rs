//! What a call of a table function does to the columns of its table, for
//! `r8dry_run()`: the core decides each change
//! (`rtemis_r8::table::changes`); this module converts the columns of the
//! table and of the result, and the changes.
//!
//! spec: R8/io#a-dry-run-of-a-call

use extendr_api::Result;
use extendr_api::prelude::*;
use rtemis_r8::table::changes::{ResultColumn, changes};

/// What a call does to the columns of its table
///
/// The columns of the table, those of the call's result, and what the call does
/// to each column of the table and to each column that the result adds, as the
/// core decides it (`rtemis_r8::table::changes::changes()`).
///
/// @param names Character: The names of the columns of the table, in order.
/// @param types Character: Their types, as `r8columns()` writes them.
/// @param to Character: The names of the columns of the result, in order.
/// @param from Character: The column of the table that each comes from, `NA` for
///   a new one.
/// @param types_to Character: Their types, `NA` where unknown.
/// @param replaced Logical: Whether the values of each are new.
/// @return List: `table`, `column`, `to`, `change`, `type`, and `type_to`, each
///   with an element for each column of the table, in order, then for each
///   column that the result adds, as `R8::ChangedColumns` holds them.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_table_changes(
    names: Strings,
    types: Strings,
    to: Strings,
    from: Strings,
    types_to: Strings,
    replaced: Logicals,
) -> Result<Robj> {
    let names: Vec<&str> = names.iter().map(|s| s.as_ref()).collect();
    let types: Vec<Option<&str>> = types.iter().map(text).collect();
    let result: Vec<ResultColumn<'_>> = to
        .iter()
        .zip(from.iter())
        .zip(types_to.iter())
        .zip(replaced.iter())
        .map(|(((name, from), ty), replaced)| ResultColumn {
            name: name.as_ref(),
            from: text(from),
            ty: text(ty),
            replaced: replaced.is_true(),
        })
        .collect();
    let out = changes(&names, &types, &result);
    let strings = |x: Vec<Option<&str>>| -> Robj {
        x.into_iter()
            .map(|s| s.map_or_else(Rstr::na, Rstr::from))
            .collect::<Strings>()
            .into()
    };
    let mut list = List::from_values([
        strings(out.iter().map(|c| c.column.as_ref().map(|_| "x")).collect()),
        strings(out.iter().map(|c| c.column.as_deref()).collect()),
        strings(out.iter().map(|c| c.to.as_deref()).collect()),
        strings(out.iter().map(|c| Some(c.change.name())).collect()),
        strings(out.iter().map(|c| c.ty.as_deref()).collect()),
        strings(out.iter().map(|c| c.ty_to.as_deref()).collect()),
    ]);
    list.set_names(["table", "column", "to", "change", "type", "type_to"])?;
    Ok(list.into())
}

/// The string `s`, `None` where it is missing.
fn text(s: &Rstr) -> Option<&str> {
    (!s.is_na()).then(|| s.as_ref())
}

extendr_module! {
    mod changes;
    fn r8_table_changes;
}
