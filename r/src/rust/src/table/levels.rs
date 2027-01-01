//! The levels of a categorical column of a table, stated by `r8set_levels()` and renamed
//! by `r8rename_levels()`: functions of R8 whose bodies are in Rust ([`SET_LEVELS`],
//! [`RENAME_LEVELS`]). The routine `native` checks the arguments against the declaration
//! and calls the body. The core decides the levels and the code of each cell
//! (`rtemis_r8::table::levels::relevel()`), and the column is set as `r8set()` sets one
//! that it converts (`super::set_columns()`).

use std::borrow::Cow;

use extendr_api::{GetSexp, Result, Robj, SEXP};
use rtemis_r8::access::Access;
use rtemis_r8::metadata::ColumnKind;
use rtemis_r8::problem::Segment;
use rtemis_r8::table::assign::NotAssigned;
use rtemis_r8::table::levels::{
    HeldCells, HeldColumn, LevelsCall, NotReleveled, relevel, states_levels,
};
use rtemis_r8::validate::ValueError;

use super::{
    Held, Mode, column_positions, columns_refusal, ints, memory_refused, not_held_refusal_of,
    refusal, set_columns,
};
use crate::construct::{coded_factor, problems};
use crate::rview::{RView, attr, is_null, refusal_syntax, strings, sym_levels, xlen};

/// The row of `r8set_levels()` among R8's functions whose bodies are in Rust
/// (`crate::exports::r8_register_own()`): its body, which the routine `native` calls with
/// the checked arguments.
pub(crate) const SET_LEVELS: crate::exports::Own = crate::exports::Own {
    name: "R8::set_levels",
    params: &["x", "column", "levels", "verbosity"],
    body: set_levels_body,
    dry_run: None,
    explain: None,
    generic: None,
};

/// The row of `r8rename_levels()`, as [`SET_LEVELS`] is.
pub(crate) const RENAME_LEVELS: crate::exports::Own = crate::exports::Own {
    name: "R8::rename_levels",
    params: &["x", "column", "from", "to", "verbosity"],
    body: rename_levels_body,
    dry_run: None,
    explain: None,
    generic: None,
};

/// The body of `r8set_levels()`: the table value `x` whose column `column` has the levels
/// `levels`, where `NULL` states none and is refused. A refusal is the slot's
/// (`crate::exports::refuse()`).
///
/// # Safety
///
/// R8's routine `native` calls it with the checked arguments of the call, in the order of
/// `SET_LEVELS.params`.
unsafe extern "C" fn set_levels_body(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    crate::exports::own_status(&SET_LEVELS, result, err, || {
        super::rename::arity(&SET_LEVELS, n)?;
        let arg = |k: usize| unsafe { *argv.add(k) as SEXP };
        let given = (!is_null(arg(2))).then(|| texts(arg(2)));
        let levels: Option<Vec<&str>> = given.as_deref().map(refs);
        let call = LevelsCall::Set(levels.as_deref());
        releveled(arg(0), arg(1), call, crate::rview::int_elt(arg(3), 0))
    })
}

/// The body of `r8rename_levels()`: the table value `x` with the levels `from` of its
/// column `column` named `to`. A refusal is the slot's.
///
/// # Safety
///
/// As [`set_levels_body`], in the order of `RENAME_LEVELS.params`.
unsafe extern "C" fn rename_levels_body(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    crate::exports::own_status(&RENAME_LEVELS, result, err, || {
        super::rename::arity(&RENAME_LEVELS, n)?;
        let arg = |k: usize| unsafe { *argv.add(k) as SEXP };
        let (from, to) = (texts(arg(2)), texts(arg(3)));
        let (from, to) = (refs(&from), refs(&to));
        let call = LevelsCall::Rename {
            from: &from,
            to: &to,
        };
        releveled(arg(0), arg(1), call, crate::rview::int_elt(arg(4), 0))
    })
}

/// The strings of `x`, a character vector without missing ones.
fn texts<'a>(x: SEXP) -> Vec<Cow<'a, str>> {
    strings(x).into_iter().flatten().collect()
}

fn refs<'a>(x: &'a [Cow<'_, str>]) -> Vec<&'a str> {
    x.iter().map(|s| &**s).collect()
}

/// The table value `x` with the levels of its column `column` as `call` states them, or
/// the refusal.
fn releveled(
    x: SEXP,
    column: SEXP,
    call: LevelsCall<'_>,
    verbosity: i32,
) -> Result<std::result::Result<Robj, Robj>> {
    crate::interrupt::interruptible(x, || {
        let h = match Held::from_value(x) {
            Ok(h) => h,
            Err(e) => return Ok(Err(not_held_refusal_of(e, "x", x))),
        };
        let at = match column_positions(column, &h) {
            Ok(at) => at[0] as usize,
            Err(e) => return Ok(Err(columns_refusal(e, "column", &h, column))),
        };
        let _mode = Mode::of_call(verbosity, false, false, false);
        with_levels(&h, at, call)
    })
}

/// The table value `h` with the levels of its column at `at` as `call` states them, or the
/// refusal.
fn with_levels(
    h: &Held,
    at: usize,
    call: LevelsCall<'_>,
) -> Result<std::result::Result<Robj, Robj>> {
    let (v, name) = (h.column(at), h.name(at));
    let kind = match RView::Whole(v).column_kind(&name, RView::Whole(v)) {
        Ok(kind) => kind,
        Err(e) => {
            let of = vec![Segment::Column(name.to_string())];
            return Ok(Err(problems(&[ValueError::of_form(e, of)])?));
        }
    };
    let (own, held, stored, text);
    let cells = match kind {
        ColumnKind::Factor { .. } => {
            own = texts(attr(v, sym_levels()));
            held = refs(&own);
            HeldCells::Codes {
                levels: &held,
                codes: &ints(v),
            }
        }
        ColumnKind::Character => {
            stored = strings(v);
            text = |i: usize| stored[i].as_deref();
            HeldCells::Texts(xlen(v), &text)
        }
        kind => HeldCells::Other(kind),
    };
    let declared = h.declared(Some(at), &name);
    let type_name = h.q.to_string();
    let column = HeldColumn {
        name: &name,
        cells,
        sensitive: h.meta.is_sensitive(at) || declared.is_some_and(|c| c.sensitive),
        declared_by: declared
            .filter(|c| states_levels(&c.ty))
            .map(|_| &*type_name),
    };
    let refused = |memory| refusal(&memory_refused(call.function(), &memory, Some(h.rows)));
    let made = match relevel(&column, &call) {
        Ok(made) => made,
        Err(NotReleveled::Refused(r)) => return Ok(Err(refusal(&r.record(&refusal_syntax())))),
        Err(NotReleveled::Memory(m)) => return Ok(Err(refused(m))),
    };
    let ordered = kind == ColumnKind::Factor { ordered: true };
    let ty = made.stored_type(h.meta.stored_type(at), ordered);
    let class: &[&str] = match ordered {
        true => &["ordered", "factor"],
        false => &["factor"],
    };
    let new = crate::table::own(coded_factor(
        xlen(v),
        &made.levels,
        class,
        |codes| match &made.codes {
            Some(new) => codes.copy_from_slice(new),
            None => codes.copy_from_slice(&ints(v)),
        },
    ));
    let types = [declared.is_none().then_some(ty)];
    let columns = [unsafe { new.get() }];
    let conversion = match made.keeps_distinct {
        true => super::Conversion::Distinct,
        false => super::Conversion::Cells,
    };
    let set = set_columns(
        h,
        &[&name],
        &columns,
        &[],
        &types,
        &[],
        &[],
        &[],
        None,
        &[],
        &[conversion],
    )?;
    Ok(match set {
        Ok(v) => {
            if let Some(removed) = made.removed {
                crate::conversion::note_levels_removed(removed);
            }
            Ok(v)
        }
        Err(NotAssigned::Refused(r)) => Err(refusal(&r.diagnostic(&refusal_syntax()))),
        Err(NotAssigned::Memory(m)) => Err(refused(m)),
        Err(NotAssigned::Problems(errors)) => Err(problems(&errors)?),
    })
}
