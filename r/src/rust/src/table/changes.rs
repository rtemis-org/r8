//! What a call of a table function does to the columns of its table, for
//! `r8dry_run()`: the core decides each change
//! (`rtemis_r8::table::changes`) and composes the print of a value of
//! `R8::Changes` (`rtemis_r8::table::changes::text`); this module converts the
//! columns of the table and of the result, and the changes, and passes the
//! value to the print.
//!
//! spec: R8/io#a-dry-run-of-a-call

use extendr_api::Result;
use extendr_api::SEXP;
use extendr_api::prelude::*;
use rtemis_r8::layout::{LayoutOptions, TableStyle, withheld_notation};
use rtemis_r8::name::QualifiedName;
use rtemis_r8::table::changes::text::text_of;
use rtemis_r8::table::changes::{Change, ChangedColumn, ResultColumn, changes};

use super::{Held, fail, type_notations};
use crate::rview::strings;
use extendr_ffi::{LOGICAL_ELT, R_NaString, R_xlen_t, SET_STRING_ELT, STRING_ELT};

/// What a call does to the columns of its table
///
/// The columns of the table `x`, those of the call's result, and what the call
/// does to each column of the table and to each column that the result adds,
/// as the core decides it (`rtemis_r8::table::changes::changes()`), by
/// position: each name and type is the string of R that holds it, the type of
/// a column of `x` in the core's notation (`type_notations()`), and each change
/// the core's label (`Change::name()`), one string for each label. The types
/// are compared whole, and then written with the number of a factor's levels
/// where the type of `x` marks the column `sensitive` or
/// `options(r8.show_values = FALSE)` holds.
///
/// @param x An R8 table.
/// @param result List: The columns of the result, in order: their names
///   (character); the column of the table that each comes from (character,
///   `NA` for a new one); their types (character, `NA` where unknown); and
///   whether the values of each are new (logical).
/// @return List: `table`, `column`, `to`, `change`, `type`, and `type_to`, each
///   with an element for each column of the table, in order, then for each
///   column that the result adds, as `R8::ChangedColumns` holds them.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_table_changes(x: Robj, result: List) -> Result<Robj> {
    let h = Held::of(unsafe { x.get() }).map_err(fail)?;
    let [to, from, types_to, replaced] = [0, 1, 2, 3].map(|k| result.elt(k).unwrap_or_default());
    let types = type_notations(&h)?;
    let names: Vec<&str> = h.names.iter().map(|s| &**s).collect();
    let [ty, to_t, from_t, ty_to] =
        [&types, &to, &from, &types_to].map(|v| strings(unsafe { v.get() }));
    let result: Vec<ResultColumn<'_>> = (0..to_t.len())
        .map(|j| ResultColumn {
            name: to_t[j].as_deref().unwrap_or_default(),
            from: from_t[j].as_deref(),
            ty: ty_to[j].as_deref(),
            replaced: unsafe { LOGICAL_ELT(replaced.get(), j as R_xlen_t) } == 1,
        })
        .collect();
    let ty: Vec<Option<&str>> = ty.iter().map(Option::as_deref).collect();
    let out = changes(&names, &ty, &result);
    // The declared columns that the type of `x` marks, few, read by name.
    let marked: std::collections::HashSet<&str> = (h.def().columns.iter())
        .filter(|c| c.field.sensitive)
        .map(|c| c.name.as_str())
        .collect();
    let hides = crate::rview::hides_values();
    let withheld = |c: &ChangedColumn| hides || c.column.is_some_and(|i| marked.contains(names[i]));
    let na = unsafe { R_NaString };
    let at = |v: &Robj, k: Option<usize>| k.map_or(na, |k| unsafe { STRING_ELT(v.get(), k as _) });
    let names_of = unsafe { Robj::from_sexp(h.names_of) };
    let (table, labels) = (Rstr::from("x"), Change::ALL.map(|c| Rstr::from(c.name())));
    let x = unsafe { table.get() };
    let label = labels.each_ref().map(|l| unsafe { l.get() });
    let pick: [&dyn Fn(&ChangedColumn) -> SEXP; 6] = [
        &|c| c.column.map_or(na, |_| x),
        &|c| at(&names_of, c.column),
        &|c| at(&to, c.to),
        &|c| label[c.change as usize],
        &|c| match c.column.and_then(|k| ty[k]) {
            Some(t) if withheld(c) => crate::construct::mkchar(&withheld_notation(t)),
            _ => at(&types, c.column),
        },
        &|c| match c.to.and_then(|k| ty_to[k].as_deref()) {
            Some(t) if withheld(c) => crate::construct::mkchar(&withheld_notation(t)),
            _ => at(&types_to, c.to),
        },
    ];
    let cols = pick.map(|f| {
        let v = Strings::new(out.len());
        for (i, c) in out.iter().enumerate() {
            unsafe { SET_STRING_ELT(v.get(), i as R_xlen_t, f(c)) };
        }
        v
    });
    let mut list = List::from_values(cols);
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
    let text = text_of(crate::rview::RView::Whole(xs), &ty, &*docs, &options);
    Ok(text.map_or_else(|| Robj::from(()), |t| crate::text::text_to_r(&t).into()))
}

extendr_module! {
    mod changes;
    fn r8_table_changes;
    fn r8_changes_text;
}
