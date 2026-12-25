//! Columns under new names, `r8rename()`, and the names of a table's columns
//! cleaned in a style, `r8clean_names()`: functions of R8 whose bodies are in
//! Rust ([`RENAME`], [`CLEAN_NAMES`]). The routine `native` checks the
//! arguments against the declaration and calls the body, and the function's
//! companion of the dry run calls the body of its dry run; both bodies of a
//! function read the call alike and rename alike (`super::renamed()`).
//!
//! spec: R8/raven#operations

use extendr_api::SEXP;
use extendr_api::prelude::*;
use extendr_api::{Error, Result};
use rtemis_r8::name::clean::{Cleaning, Style};
use rtemis_r8::table::rename::clean_names;
use std::collections::HashMap;

use super::{Held, dry_run_of, is_refusal, list_rows, not_held_refusal_of, renamed};
use crate::rview::{string_elt, strings, xlen};
use extendr_ffi::{R_xlen_t, STRING_ELT};

/// The row of `r8rename()` among R8's functions whose bodies are in Rust
/// (`crate::exports::r8_register_own()`): its body, which the routine `native`
/// calls with the checked arguments, and the body of its dry run, which its
/// companion calls through the routine `companion`.
pub(crate) const RENAME: crate::exports::Own = crate::exports::Own {
    name: "R8::rename",
    params: &["x", "from", "to", "verbosity"],
    body: rename_body,
    dry_run: Some(rename_dry_run),
    explain: None,
    generic: None,
};

/// The row of `r8clean_names()` among R8's functions whose bodies are in Rust,
/// as [`RENAME`] is.
pub(crate) const CLEAN_NAMES: crate::exports::Own = crate::exports::Own {
    name: "R8::clean_names",
    params: &["x", "style", "ascii", "keep_names", "like", "verbosity"],
    body: clean_names_body,
    dry_run: Some(clean_names_dry_run),
    explain: None,
    generic: None,
};

/// The argument `k` of the `n` checked arguments `argv`.
///
/// # Safety
///
/// `k` is below `n`, the length of `argv`.
unsafe fn arg(argv: *const rtemis_r8::abi::Sexp, k: usize) -> SEXP {
    unsafe { *argv.add(k) as SEXP }
}

/// An error where a body receives other than the arguments of its row.
fn arity(row: &crate::exports::Own, n: usize) -> Result<()> {
    if n == row.params.len() {
        return Ok(());
    }
    Err(Error::Other(format!(
        "the body of `{}` takes {} arguments, and received {n}",
        rtemis_r8::problem::r::r_function(row.name),
        row.params.len()
    )))
}

/// The body of `r8rename()`: the table value `x` with the columns `from` named
/// `to` (`super::renamed()`). A refusal is the slot's
/// (`crate::exports::refuse()`).
///
/// # Safety
///
/// R8's routine `native` calls it with the checked arguments of the call, in
/// the order of `RENAME.params`.
unsafe extern "C" fn rename_body(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    crate::exports::own_status(&RENAME, result, err, || {
        arity(&RENAME, n)?;
        let (x, from, to) = unsafe { (arg(argv, 0), arg(argv, 1), arg(argv, 2)) };
        let verbosity = crate::rview::int_elt(unsafe { arg(argv, 3) }, 0);
        let _mode = super::Mode::of_call(verbosity, false, false);
        Ok(settled(renamed(x, from, to)?))
    })
}

/// The dry-run body of `r8rename()`, for `r8dry_run(r8rename(...))`: the
/// call's checks and its rename, which reads no column but one that takes a
/// declared column's name. The result is a list of `result`, the columns of
/// the result with the column of `x` that each comes from (as
/// `result_columns()` gives them), and `rows_after`, the rows of `x`.
///
/// # Safety
///
/// As [`rename_body`].
unsafe extern "C" fn rename_dry_run(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    crate::exports::own_status(&RENAME, result, err, || {
        arity(&RENAME, n)?;
        let (x, from, to) = unsafe { (arg(argv, 0), arg(argv, 1), arg(argv, 2)) };
        let out = match settled(renamed(x, from, to)?) {
            Ok(v) => v,
            Err(refused) => return Ok(Err(refused)),
        };
        // The new names are distinct, as the rename requires.
        let to = strings(to);
        let of: HashMap<&str, R_xlen_t> = to.iter().flatten().map(|s| &**s).zip(0..).collect();
        let source = |_, name: &str| of.get(name).map(|&i| unsafe { STRING_ELT(from, i) });
        dry_run_of(unsafe { out.get() }, source, list_rows(x))
    })
}

/// The body of `r8clean_names()`: the table value `x` with the names of its
/// columns cleaned (`CleanCall::clean()`). The facts of the cleaning that its
/// message states, the names that lose characters and the columns that take
/// or miss a name of `like` by their clean name (`Cleaning::record()`), are
/// noted for the call's message (`names_cleaned`), which the routine `native`
/// raises at the call's `verbosity`. A refusal is the slot's.
/// spec: R8/io#cleaning-names
///
/// # Safety
///
/// R8's routine `native` calls it with the checked arguments of the call, in
/// the order of `CLEAN_NAMES.params`.
unsafe extern "C" fn clean_names_body(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    crate::exports::own_status(&CLEAN_NAMES, result, err, || {
        let call = match read_clean_call(argv, n)? {
            Ok(c) => c,
            Err(refused) => return Ok(Err(refused)),
        };
        let _mode = super::Mode::of_call(call.verbosity, false, false);
        let (cleaning, out) = match call.clean(call.keep_names)? {
            Ok(c) => c,
            Err(refused) => return Ok(Err(refused)),
        };
        crate::conversion::note_names_cleaned(cleaning);
        Ok(Ok(out.map_or_else(
            || unsafe { Robj::from_sexp(call.x) },
            |(v, _)| v,
        )))
    })
}

/// The dry-run body of `r8clean_names()`, for `r8dry_run(r8clean_names(...))`:
/// the call's checks and its rename, without the facts that `keep_names`
/// adds. The result is that of [`rename_dry_run`], each column of the result
/// from the column of `x` at its position in the rename.
///
/// # Safety
///
/// As [`clean_names_body`].
unsafe extern "C" fn clean_names_dry_run(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    crate::exports::own_status(&CLEAN_NAMES, result, err, || {
        let call = match read_clean_call(argv, n)? {
            Ok(c) => c,
            Err(refused) => return Ok(Err(refused)),
        };
        let (out, order) = match call.clean(false)? {
            Ok((_, Some(out))) => out,
            Ok((_, None)) => (unsafe { Robj::from_sexp(call.x) }, None),
            Err(refused) => return Ok(Err(refused)),
        };
        let at = |j: usize| order.as_ref().map_or(j, |o| o[j]) as R_xlen_t;
        let source = |j, _: &str| Some(unsafe { STRING_ELT(call.h.names_of, at(j)) });
        dry_run_of(unsafe { out.get() }, source, call.h.rows)
    })
}

/// A value, or the refusal that [`renamed`] gives in its place.
fn settled(v: Robj) -> std::result::Result<Robj, Robj> {
    if is_refusal(&v) { Err(v) } else { Ok(v) }
}

/// A call of `r8clean_names()`, read from its checked arguments: the table
/// value `x` and its table `h`, the table `like`, the style, `ascii`,
/// `keep_names`, and `verbosity`.
struct CleanCall {
    x: SEXP,
    h: Held,
    like: Option<Held>,
    style: Style,
    ascii: bool,
    keep_names: bool,
    verbosity: i32,
}

/// The value of a cleaning, with the position in `x` of each of its columns
/// where the rename moves one.
type CleanedValue = (Robj, Option<Vec<usize>>);

/// The cleaning of a call and the value of its rename, or the refusal.
type Cleaned = std::result::Result<(Cleaning, Option<CleanedValue>), Robj>;

impl CleanCall {
    /// The core's cleaning of the names of `x` (`clean_names()`), with
    /// `keep_names` as given, and the value of its rename, `None` where every
    /// name is clean; or the refusal of a clean name that a declared column's
    /// values do not satisfy, or of the rename of a declared column.
    fn clean(&self, keep_names: bool) -> Result<Cleaned> {
        crate::interrupt::interruptible(self.x, || {
            let h = &self.h;
            let names: Vec<&str> = h.names.iter().map(|s| &**s).collect();
            let like = self.like.as_ref();
            let given: Vec<&str> = like
                .iter()
                .flat_map(|l| l.names.iter().map(|s| &**s))
                .collect();
            let like = like.map(|l| (l.def(), &*l.meta, &given[..]));
            let at = |t: &str| h.position(t);
            let options = (self.style, self.ascii, keep_names);
            let mut taken = super::Taken::default();
            let check = super::values_check(h, &mut taken);
            let c = match clean_names(h.def(), &h.q, &h.meta, &names, &at, options, like, check) {
                Ok(c) => c,
                Err(r) => return super::rename_refusal(r).map(Err),
            };
            let Some(r) = c.renamed else {
                return Ok(Ok((c.cleaning, None)));
            };
            let order = r.columns.clone();
            let new_name =
                |i: usize| crate::construct::mkchar(&c.cleaning.names[c.from[i] as usize]);
            let out = super::renamed_value(h, &c.from, r, taken, None, new_name)?;
            Ok(Ok((c.cleaning, Some((out, order)))))
        })
    }
}

/// The call of `r8clean_names()` of the checked arguments `argv`, `n` of them
/// in the order of `CLEAN_NAMES.params`, or its refusal: of `x` or `like` that
/// R8 does not hold as a table. The declaration checks `style`, one of the six,
/// and `ascii` and `keep_names`, flags.
fn read_clean_call(
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
) -> Result<std::result::Result<CleanCall, Robj>> {
    arity(&CLEAN_NAMES, n)?;
    let a = |k| unsafe { arg(argv, k) };
    let (x, style, ascii, keep, like, verbosity) = (a(0), a(1), a(2), a(3), a(4), a(5));
    let verbosity = crate::rview::int_elt(verbosity, 0);
    let style = string_elt(style, 0)
        .and_then(|s| Style::parse(&s))
        .ok_or_else(|| Error::Other("`style` is not one of the six styles".to_string()))?;
    let flag = |v: SEXP| xlen(v) == 1 && unsafe { extendr_ffi::LOGICAL_ELT(v, 0) } == 1;
    let h = match Held::from_value(x) {
        Ok(h) => h,
        Err(e) => return Ok(Err(not_held_refusal_of(e, "x", x))),
    };
    let like = if unsafe { like == extendr_ffi::R_NilValue } {
        None
    } else {
        match Held::from_value(like) {
            Ok(l) => Some(l),
            Err(e) => return Ok(Err(not_held_refusal_of(e, "like", like))),
        }
    };
    Ok(Ok(CleanCall {
        x,
        h,
        like,
        style,
        ascii: flag(ascii),
        keep_names: flag(keep),
        verbosity,
    }))
}
