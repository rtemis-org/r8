//! The columns of a table that an `each()` value selects, or the items of a
//! list, names and `each()` values, `r8select()`, and the table without them,
//! `r8drop()`: the methods of the generics `R8::select` and `R8::drop` for a
//! table and an `each()` ([`SELECT_EACH`], [`DROP_EACH`]) and for a table and a
//! list ([`SELECT_LIST`], [`DROP_LIST`]), functions of R8 whose bodies are in
//! Rust. The core resolves the selection against the table's columns and base
//! types without reading a cell (`super::each_columns()`,
//! `rules::calc::selection_of_items()`), each by its position, and the body
//! keeps or leaves out the columns selected as the methods for names do
//! (`super::kept()`), over the table that it reads once. The dry-run body of
//! each describes the result and the columns that each `each()` considers.

use extendr_api::Result;
use extendr_api::SEXP;
use extendr_api::prelude::*;
use extendr_ffi::SEXPTYPE;
use rtemis_r8::diagnostic::tables::{
    Check, Internal, SelectListFault, select_items_problem, select_list_refusal,
};
use rtemis_r8::diagnostic::{Object, Received};
use rtemis_r8::ir::Logic;
use rtemis_r8::problem::RSyntax;
use rtemis_r8::rules::each::{ARGUMENTS, SelectItem};
use rtemis_r8::table::extract::ExtractCall;

use super::{
    Give, Held, body_arguments_refusal, each_columns, each_selections, is_refusal, kept, names_of,
    not_computed_refusal, not_held_refusal_of, refusal, with_members,
};
use crate::rview::{RView, inherits, list_member, sexptype, string_elt, xlen};

/// The row of `select_each()`, the method of `r8select()` for an `each()`,
/// among R8's functions whose bodies are in Rust
/// (`crate::exports::r8_register_own()`).
pub(crate) const SELECT_EACH: crate::exports::Own = crate::exports::Own {
    name: "R8::select_each",
    params: &["x", "columns", "verbosity"],
    body: select_each_body,
    dry_run: Some(select_each_dry_run),
    explain: None,
    generic: Some("R8::select"),
};

/// The row of `drop_each()`, the method of `r8drop()` for an `each()`, among
/// R8's functions whose bodies are in Rust.
pub(crate) const DROP_EACH: crate::exports::Own = crate::exports::Own {
    name: "R8::drop_each",
    params: &["x", "columns", "verbosity"],
    body: drop_each_body,
    dry_run: Some(drop_each_dry_run),
    explain: None,
    generic: Some("R8::drop"),
};

/// The row of `select_list()`, the method of `r8select()` for a list of names
/// and `each()` values, among R8's functions whose bodies are in Rust.
pub(crate) const SELECT_LIST: crate::exports::Own = crate::exports::Own {
    name: "R8::select_list",
    params: &["x", "columns", "verbosity"],
    body: select_list_body,
    dry_run: Some(select_list_dry_run),
    explain: None,
    generic: Some("R8::select"),
};

/// The row of `drop_list()`, the method of `r8drop()` for a list of names and
/// `each()` values, among R8's functions whose bodies are in Rust.
pub(crate) const DROP_LIST: crate::exports::Own = crate::exports::Own {
    name: "R8::drop_list",
    params: &["x", "columns", "verbosity"],
    body: drop_list_body,
    dry_run: Some(drop_list_dry_run),
    explain: None,
    generic: Some("R8::drop"),
};

/// The refusal of an `r8_each` without its call.
fn each_call_refusal() -> Robj {
    refusal(&Internal::record_of(&Check::EachCall, &RSyntax))
}

/// The columns that the `each()` value `each` selects in the table `h`, whose
/// value is `x`, each by its position, and the columns that it considers.
fn of_each(h: &Held, x: SEXP, each: SEXP) -> Result<std::result::Result<(Vec<usize>, Robj), Robj>> {
    let Some(expr) = list_member(each, "expr") else {
        return Ok(Err(each_call_refusal()));
    };
    Ok(each_columns(h, x, expr)?.map(|e| {
        let selections = each_selections([(None, e.text.as_str(), e.considered.as_slice())]);
        (e.selected, selections)
    }))
}

/// An item of a list that selects columns.
enum Item {
    Name(String),
    Each(Logic),
}

impl Item {
    fn select(&self) -> SelectItem<'_> {
        match self {
            Item::Name(name) => SelectItem::Name(name),
            Item::Each(call) => SelectItem::Each(call),
        }
    }
}

/// The call that the `each()` value `each` holds, its member `expr`.
fn call_of(each: SEXP) -> Option<Logic> {
    crate::irde::from_r::<Logic>(list_member(each, "expr")?).ok()
}

/// The strings of `x`, a character vector without a class and without a
/// missing string.
fn plain_texts(x: SEXP) -> Option<Vec<String>> {
    if sexptype(x) != SEXPTYPE::STRSXP || super::reshape::is_object(x) {
        return None;
    }
    (0..xlen(x))
        .map(|i| string_elt(x, i).map(|s| s.into_owned()))
        .collect()
}

/// The items that the list `columns` was written to hold, each name of a
/// character vector an item of its own, and whether it holds the parts of an
/// `each()`: `c("id", each(base_type = "double"))` gives the members of the
/// `each()` as elements of one list, in their order, which are read as that
/// `each()`. `None` where an element is something else.
fn items_meant(columns: SEXP) -> Option<(Vec<Item>, bool)> {
    let names = names_of(columns);
    let of_each: Vec<&str> = ARGUMENTS.into_iter().chain(["expr"]).collect();
    let (mut items, mut apart, mut i) = (Vec::new(), false, 0);
    while i < xlen(columns) {
        let element = crate::rview::list_elt(columns, i);
        let part = names.get(i..i + of_each.len());
        if part.is_some_and(|p| p.iter().eq(of_each.iter())) {
            let expr = crate::rview::list_elt(columns, i + of_each.len() - 1);
            items.push(Item::Each(crate::irde::from_r::<Logic>(expr).ok()?));
            apart = true;
            i += of_each.len();
            continue;
        }
        if inherits(element, "r8_each") {
            items.push(Item::Each(call_of(element)?));
        } else {
            items.extend(plain_texts(element)?.into_iter().map(Item::Name));
        }
        i += 1;
    }
    Some((items, apart))
}

/// The items of the list `columns`, each one name or an `each()`, or the
/// refusal of the first element that is neither, of the parts of an `each()`
/// that `c()` took apart, and of an item with a name.
fn list_items(columns: SEXP) -> std::result::Result<Vec<Item>, Robj> {
    let refused = |fault: SelectListFault, meant: Option<Vec<Item>>| {
        let meant: Option<Vec<SelectItem<'_>>> =
            (meant.as_ref()).map(|m| m.iter().map(Item::select).collect());
        Err(refusal(&select_list_refusal(
            &fault,
            meant.as_deref(),
            &RSyntax,
        )))
    };
    let mut items = Vec::with_capacity(xlen(columns));
    for at in 0..xlen(columns) {
        let element = crate::rview::list_elt(columns, at);
        if inherits(element, "r8_each") {
            items.push(Item::Each(call_of(element).ok_or_else(each_call_refusal)?));
            continue;
        }
        if let Some([name]) = plain_texts(element).as_deref() {
            items.push(Item::Name(name.clone()));
            continue;
        }
        let (meant, apart) = items_meant(columns).unzip();
        if apart == Some(true) {
            return refused(SelectListFault::TakenApart, meant);
        }
        let missing = sexptype(element) == SEXPTYPE::STRSXP
            && xlen(element) == 1
            && string_elt(element, 0).is_none();
        let received = if missing {
            Received {
                text: Some("NA".to_string()),
                ..Received::of(Object::Other)
            }
        } else {
            crate::diagnostic::received_of(element)
        };
        return refused(SelectListFault::Item { at, received }, meant);
    }
    if let Some((at, name)) =
        (names_of(columns).into_iter().enumerate()).find(|(_, n)| !n.is_empty())
    {
        let column = match &items[at] {
            Item::Name(column) => Some(column.clone()),
            Item::Each(_) => None,
        };
        return refused(SelectListFault::Named { at, name, column }, None);
    }
    Ok(items)
}

/// The columns that the items of the list `columns` give in the table `h`,
/// whose value is `x`, each by its position, and the columns that each
/// `each()` among them considers, `NULL` for a list without one.
fn of_list(
    h: &Held,
    x: SEXP,
    columns: SEXP,
) -> Result<std::result::Result<(Vec<usize>, Robj), Robj>> {
    let items = match list_items(columns) {
        Ok(items) => items,
        Err(refused) => return Ok(Err(refused)),
    };
    let items: Vec<SelectItem<'_>> = items.iter().map(Item::select).collect();
    let found = rtemis_r8::rules::calc::selection_of_items(RView::Whole(x), h.def(), &items);
    let (selected, selections) = match found {
        Ok(Ok(s)) => s,
        Ok(Err(fault)) => {
            let names: Vec<String> = h.names.iter().map(|n| n.to_string()).collect();
            let d = select_items_problem(&fault, &items, &names, &RSyntax);
            return Ok(Err(refusal(&d)));
        }
        Err(e) => return Ok(Err(not_computed_refusal(e, &[], false, false))),
    };
    if selections.is_empty() {
        return Ok(Ok((selected, Robj::from(()))));
    }
    let texts: Vec<String> = selections
        .iter()
        .map(|s| rtemis_r8::rules::text::text_in(&s.each, &RSyntax))
        .collect();
    let each = selections
        .iter()
        .zip(&texts)
        .map(|(s, text)| (Some(s.entry + 1), text.as_str(), s.columns.as_slice()));
    Ok(Ok((selected, each_selections(each))))
}

/// What the method `own` gives, as `give` states, of the checked arguments
/// `argv`, `n` of them in the order of its row's `params`: the table value `x`
/// and `columns`, an `each()` value or a list, with the columns that each
/// `each()` considers, as [`each_selections()`](super::each_selections) gives
/// them; or the refusal: of arguments of another count, of `x` that R8 does
/// not hold as a table, of an `each()` without its call, of a list that holds
/// something else, and of a selection that does not fit the table. The table
/// is read once ([`Held`]). The message of the rules that the result leaves
/// names the generic, `r8select()` or `r8drop()`.
fn kept_of(
    own: &crate::exports::Own,
    give: Give,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
) -> Result<std::result::Result<(Robj, Robj), Robj>> {
    if n != own.params.len() {
        return Ok(Err(body_arguments_refusal(own, n)));
    }
    let (x, columns) = unsafe { (*argv as SEXP, *argv.add(1) as SEXP) };
    let h = match Held::from_value(x) {
        Ok(h) => h,
        Err(e) => return Ok(Err(not_held_refusal_of(e, "x", x))),
    };
    let found = if [SELECT_LIST.name, DROP_LIST.name].contains(&own.name) {
        of_list(&h, x, columns)?
    } else {
        of_each(&h, x, columns)?
    };
    let (selected, selections) = match found {
        Ok(s) => s,
        Err(refused) => return Ok(Err(refused)),
    };
    // The methods of `r8select()` keep the columns selected, and those of
    // `r8drop()` the others.
    let call = match own.generic {
        g if g == SELECT_EACH.generic => ExtractCall::Select,
        _ => ExtractCall::Drop,
    };
    let v = kept(&h, selected, call, give)?;
    if is_refusal(&v) {
        return Ok(Err(v));
    }
    Ok(Ok((v, selections)))
}

/// The body of the method `own` that gives `give`: the
/// value of [`kept_of()`], or for `r8dry_run()` a list of `result` and
/// `rows_after` (`super::kept_description()`) and `selections`, the columns
/// that the `each()` considers. A refusal is the slot's
/// (`crate::exports::refuse()`), and the routine `native` raises the message
/// of the rules that the result leaves at the call's `verbosity`.
fn body(
    own: &crate::exports::Own,
    give: Give,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    crate::exports::own_status(own, result, err, || {
        Ok(kept_of(own, give, argv, n)?.map(|(v, s)| match give {
            Give::Value => v,
            Give::DryRun => with_members(v, &[("selections", s)]),
        }))
    })
}

/// Defines the routine `$name` of the ABI, the body of the method `$own` that
/// gives `Give::$give`.
macro_rules! routine {
    ($(#[$doc:meta])* $name:ident, $own:ident, $give:ident) => {
        $(#[$doc])*
        ///
        /// # Safety
        ///
        /// R8's routine `native` or `companion` calls it with the three checked
        /// arguments.
        unsafe extern "C" fn $name(
            _inputs: *const rtemis_r8::abi::CallInputs,
            argv: *const rtemis_r8::abi::Sexp,
            n: usize,
            result: *mut rtemis_r8::abi::Sexp,
            err: *mut rtemis_r8::abi::Error,
        ) -> rtemis_r8::abi::Status {
            body(&$own, Give::$give, argv, n, result, err)
        }
    };
}

routine!(
    /// The body of `select_each()`: the columns of the table value `x` that the
    /// `each()` value `columns` selects, in selection order.
    select_each_body,
    SELECT_EACH,
    Value
);
routine!(
    /// The dry-run body of `select_each()`.
    select_each_dry_run,
    SELECT_EACH,
    DryRun
);
routine!(
    /// The body of `drop_each()`: the table value `x` without the columns that
    /// the `each()` value `columns` selects.
    drop_each_body,
    DROP_EACH,
    Value
);
routine!(
    /// The dry-run body of `drop_each()`.
    drop_each_dry_run,
    DROP_EACH,
    DryRun
);
routine!(
    /// The body of `select_list()`: the columns of the table value `x` that the
    /// items of the list `columns` give, in the order of the items.
    select_list_body,
    SELECT_LIST,
    Value
);
routine!(
    /// The dry-run body of `select_list()`.
    select_list_dry_run,
    SELECT_LIST,
    DryRun
);
routine!(
    /// The body of `drop_list()`: the table value `x` without the columns that
    /// the items of the list `columns` give.
    drop_list_body,
    DROP_LIST,
    Value
);
routine!(
    /// The dry-run body of `drop_list()`.
    drop_list_dry_run,
    DROP_LIST,
    DryRun
);
