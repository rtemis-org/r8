//! What a call of a table function does to the columns of its table, for
//! `r8dry_run()`: the core decides each change
//! (`rtemis_r8::table::changes`) and composes the print of a value of
//! `R8::Changes` (`rtemis_r8::table::changes::text`); this module converts the
//! columns of the table and of the result, and the changes, and passes the
//! value to the print.
//!
//! spec: R8/io#a-dry-run-of-a-call

use extendr_api::Result;
use extendr_api::prelude::*;
use rtemis_r8::layout::{LayoutOptions, TableStyle};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::table::changes::text::text_of;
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

/// The text of a value of `R8::Changes`
///
/// The core reads the value through its view (`RView`) and composes the text
/// (`rtemis_r8::table::changes::text::text_of()`).
///
/// @param x A value of `R8::Changes`.
/// @param width Integer: The width of a line, in characters.
/// @param unicode Logical: Whether the text writes characters outside ASCII.
/// @param style Character: The style of the grid, `"box"` or `"grid"`.
/// @return List: The parts of an `r8_text`, or `NULL` where `x` does not read
///   as a value of `R8::Changes` of the current declarations.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_changes_text(x: Robj, width: i32, unicode: bool, style: &str) -> Result<Robj> {
    let xs = unsafe { x.get() };
    let Some(name) = crate::value::type_name(xs) else {
        return Ok(Robj::from(()));
    };
    // A value of another declaration prints by the default layout.
    if crate::value::id(xs).is_some_and(|id| !crate::value::current(id)) {
        return Ok(Robj::from(()));
    }
    let ty = QualifiedName::parse(&name).map_err(|e| Error::Other(e.to_string()))?;
    let docs = crate::declare::snapshot()?;
    let options = LayoutOptions {
        width: width.max(20) as usize,
        unicode,
        table_style: TableStyle::parse(style).ok_or_else(|| {
            Error::Other(format!(
                "The style of a table is \"box\" or \"grid\"; \"{style}\" is not one: options(r8.table_style = \"grid\")."
            ))
        })?,
        base: 1,
        syntax: &rtemis_r8::problem::r::RSyntax,
        ..LayoutOptions::default()
    };
    Ok(
        match text_of(crate::rview::RView::Whole(xs), &ty, &*docs, &options) {
            Some(t) => crate::text::text_to_r(&t).into(),
            None => Robj::from(()),
        },
    )
}

/// The string `s`, `None` where it is missing.
fn text(s: &Rstr) -> Option<&str> {
    (!s.is_na()).then(|| s.as_ref())
}

extendr_module! {
    mod changes;
    fn r8_table_changes;
    fn r8_changes_text;
}
