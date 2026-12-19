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
use rtemis_r8::name::clean::{Cleaning, Like, Style, cleaning};

use super::{
    Held, about_columns, dry_run_list, is_refusal, list_rows, not_held_refusal_of, renamed,
    result_columns, texts_of, value,
};
use crate::rview::{string_elt, xlen};

/// The row of `r8rename()` among R8's functions whose bodies are in Rust
/// (`crate::exports::r8_register_own()`): its body, which the routine `native`
/// calls with the checked arguments, and the body of its dry run, which its
/// companion calls through the routine `companion`.
pub(crate) const RENAME: crate::exports::Own = crate::exports::Own {
    name: "R8::rename",
    params: &["x", "from", "to"],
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
    crate::exports::own_status(result, err, || {
        arity(&RENAME, n)?;
        let (x, from, to) = unsafe { (arg(argv, 0), arg(argv, 1), arg(argv, 2)) };
        Ok(settled(renamed(x, from, to)?))
    })
}

/// The dry-run body of `r8rename()`, for `r8dry_run(r8rename(...))`: the
/// call's checks and its rename, which reads no column but one that takes a
/// declared column's name. The result is a list of `result`, the columns of
/// the result with the column of `x` that each comes from (R8's
/// `dry_run_columns()`), and `rows_after`, the rows of `x`.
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
    crate::exports::own_status(result, err, || {
        arity(&RENAME, n)?;
        let (x, from, to) = unsafe { (arg(argv, 0), arg(argv, 1), arg(argv, 2)) };
        let out = match settled(renamed(x, from, to)?) {
            Ok(v) => v,
            Err(refused) => return Ok(Err(refused)),
        };
        let (from, to) = (texts_of(from), texts_of(to));
        let source = |name: &str| {
            to.iter()
                .position(|t| t == name)
                .map_or_else(|| name.to_string(), |i| from[i].clone())
        };
        dry_run_of(&out, source, list_rows(x))
    })
}

/// The body of `r8clean_names()`: the table value `x` with the names of its
/// columns cleaned (`Call::clean()`). The facts of the cleaning that its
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
    crate::exports::own_status(result, err, || {
        let call = match read_clean_call(argv, n)? {
            Ok(c) => c,
            Err(refused) => return Ok(Err(refused)),
        };
        let _mode = super::Mode::of_call(call.verbosity, false, false);
        let out = match call.clean()? {
            Ok(Some(out)) => out,
            Ok(None) => return Ok(Ok(unsafe { Robj::from_sexp(call.x) })),
            Err(refused) => return Ok(Err(refused)),
        };
        let out = if call.keep_names {
            call.with_source_names(&out)?
        } else {
            out
        };
        crate::conversion::note_names_cleaned(call.cleaning);
        Ok(Ok(out))
    })
}

/// The dry-run body of `r8clean_names()`, for `r8dry_run(r8clean_names(...))`:
/// the call's checks and its rename, without the facts that `keep_names`
/// adds. The result is that of [`rename_dry_run`].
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
    crate::exports::own_status(result, err, || {
        let call = match read_clean_call(argv, n)? {
            Ok(c) => c,
            Err(refused) => return Ok(Err(refused)),
        };
        let out = match call.clean()? {
            Ok(Some(out)) => out,
            Ok(None) => unsafe { Robj::from_sexp(call.x) },
            Err(refused) => return Ok(Err(refused)),
        };
        let source = |name: &str| {
            call.to
                .iter()
                .position(|t| t == name)
                .map_or_else(|| name.to_string(), |i| call.h.names[i].to_string())
        };
        dry_run_of(&out, source, call.h.rows)
    })
}

/// A value, or the refusal that [`renamed`] gives in its place.
fn settled(v: Robj) -> std::result::Result<Robj, Robj> {
    if is_refusal(&v) { Err(v) } else { Ok(v) }
}

/// The dry run of a rename that gives `out` of a table of `rows` rows: each
/// column of `out`, from the column of `x` that `source` names, with its type.
fn dry_run_of(
    out: &Robj,
    source: impl Fn(&str) -> String,
    rows: u64,
) -> Result<std::result::Result<Robj, Robj>> {
    let (about, _) = about_columns(unsafe { out.get() })?;
    let names = texts_of(unsafe { about[0].get() });
    let types = texts_of(unsafe { about[2].get() });
    let k = names.len();
    let from = names.iter().map(|n| Some(source(n))).collect();
    Ok(Ok(dry_run_list(
        result_columns(names, from, types, vec![false; k]),
        Robj::from(rows as f64),
        ().into(),
    )))
}

/// A call of `r8clean_names()`, read from its checked arguments: the table
/// value `x` and its table `h`, the clean names `to` of its columns, in their
/// order, with the facts of the cleaning, `keep_names`, and `verbosity`.
struct CleanCall {
    x: SEXP,
    h: Held,
    to: Vec<String>,
    cleaning: Cleaning,
    keep_names: bool,
    verbosity: i32,
}

impl CleanCall {
    /// The value of the columns of `x` under their clean names, `None` where
    /// every name is clean, or the refusal of a clean name that a declared
    /// column's values do not satisfy, or of the rename of a declared column.
    fn clean(&self) -> Result<std::result::Result<Option<Robj>, Robj>> {
        let changed: Vec<usize> = (0..self.to.len())
            .filter(|&i| self.to[i] != *self.h.names[i])
            .collect();
        if changed.is_empty() {
            return Ok(Ok(None));
        }
        let from: Robj =
            Strings::from_values(changed.iter().map(|&i| self.h.names[i].as_ref())).into();
        let to: Robj = Strings::from_values(changed.iter().map(|&i| self.to[i].as_str())).into();
        let out = renamed(self.x, unsafe { from.get() }, unsafe { to.get() })?;
        Ok(settled(out).map(Some))
    }

    /// The value `out` of the clean names, where each renamed column that the
    /// type of `out` does not declare and that holds no fact `source_name`
    /// takes its name in `x` as that fact.
    fn with_source_names(&self, out: &Robj) -> Result<Robj> {
        let h = Held::of(unsafe { out.get() }).map_err(Error::Other)?;
        let def = h.def();
        let names: Vec<&str> = h.names.iter().map(|s| &**s).collect();
        let source = |name: &str| {
            let i = self.to.iter().position(|t| t == name)?;
            (*self.h.names[i] != *name).then(|| self.h.names[i].to_string())
        };
        let meta = h.meta.map_facts(|i, f| {
            let mut f = f.cloned().unwrap_or_default();
            if f.source_name.is_none() && !def.columns.iter().any(|c| c.name.as_str() == names[i]) {
                f.source_name = source(names[i]);
            }
            f
        });
        unsafe { value(&h.q, h.columns, &names, meta, &*h.docs, h.rows) }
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
    let (x, style, ascii, keep, like, verbosity) = unsafe {
        (
            arg(argv, 0),
            arg(argv, 1),
            arg(argv, 2),
            arg(argv, 3),
            arg(argv, 4),
            arg(argv, 5),
        )
    };
    let verbosity = crate::rview::int_elt(verbosity, 0);
    let style = string_elt(style, 0)
        .and_then(|s| Style::parse(&s))
        .ok_or_else(|| Error::Other("`style` is not one of the six styles".to_string()))?;
    let flag = |v: SEXP| xlen(v) == 1 && unsafe { extendr_ffi::LOGICAL_ELT(v, 0) } == 1;
    let ascii = flag(ascii);
    let keep_names = flag(keep);
    let h = match Held::from_value(x) {
        Ok(h) => h,
        Err(e) => return Ok(Err(not_held_refusal_of(e, "x", x))),
    };
    let other = if unsafe { like == extendr_ffi::R_NilValue } {
        None
    } else {
        match Held::from_value(like) {
            Ok(l) => Some(l),
            Err(e) => return Ok(Err(not_held_refusal_of(e, "like", like))),
        }
    };
    // The fact `source_name` of each column that the type of `like` does not
    // declare; a declared column's facts are its type's.
    let like: Vec<Like<'_>> = other.as_ref().map_or_else(Vec::new, |l| {
        let def = l.def();
        l.names
            .iter()
            .enumerate()
            .map(|(i, name)| Like {
                name,
                source_name: (!def.columns.iter().any(|c| c.name.as_str() == &**name))
                    .then(|| l.meta.facts(i).and_then(|f| f.source_name.as_deref()))
                    .flatten(),
            })
            .collect()
    });
    let given: Vec<&str> = h.names.iter().map(|s| &**s).collect();
    let mut cleaning = cleaning(&given, style, ascii, &like);
    let to = std::mem::take(&mut cleaning.names);
    Ok(Ok(CleanCall {
        x,
        h,
        to,
        cleaning,
        keep_names,
        verbosity,
    }))
}
