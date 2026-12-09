//! The rows of a table where a rule is true, `r8filter()`, a function of R8
//! whose body is in Rust ([`FILTER`]): the routine `native` checks the
//! arguments against the declaration and calls the body, and the function's
//! companion of the dry run calls the body of its dry run; both bodies read
//! the call alike (`read_call()`) and choose the rows alike (`Call::rows()`).
//!
//! spec: R8/raven#operations

use extendr_api::SEXP;
use extendr_api::prelude::*;
use extendr_api::{Error, Result};
use extendr_ffi::{R_xlen_t, VECTOR_ELT};
use rtemis_r8::diagnostic::facts::{Takes, WrongKind};
use rtemis_r8::problem::RSyntax;

use super::{
    Held, IndexPart, about_columns, call_threads, choose, gather, is_refusal, not_asked_refusal,
    not_held_refusal_of, refusal, texts_of, with_columns, with_threads,
};
use crate::rview::inherits;

/// The row of `r8filter()` among R8's functions whose bodies are in Rust
/// (`crate::exports::r8_register_own()`): its body, which the routine `native`
/// calls with the checked arguments, and the body of its dry run, which its
/// companion calls through the routine `companion`.
pub(crate) const FILTER: crate::exports::Own = crate::exports::Own {
    name: "R8::filter",
    params: &["x", "rule", "n_threads"],
    body: filter_body,
    dry_run: Some(filter_dry_run),
    explain: None,
    companions: true,
    generic: None,
};

/// The body of `r8filter()`: the rows of the table value `x` where `rule` is
/// true, in their order, with every column, of the type of `x`. A refusal is
/// the slot's (`crate::exports::refuse()`).
///
/// # Safety
///
/// R8's routine `native` calls it with the checked arguments of the call, in
/// the order of `FILTER.params`.
unsafe extern "C" fn filter_body(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    crate::exports::own_status(result, err, || {
        let call = match read_call(argv, n)? {
            Ok(c) => c,
            Err(refused) => return Ok(Err(refused)),
        };
        call.run(|| call.filter())
    })
}

/// The dry-run body of `r8filter()`, for `r8dry_run(r8filter(...))`: the
/// call's checks and the evaluation of its rule over the rows, without the
/// gathering of the rows. The result is a list of `result`, every column of
/// `x` kept (R8's `dry_run_columns()`), and `rows_after`, the rows where the
/// rule is true.
///
/// # Safety
///
/// As [`filter_body`].
unsafe extern "C" fn filter_dry_run(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    crate::exports::own_status(result, err, || {
        let call = match read_call(argv, n)? {
            Ok(c) => c,
            Err(refused) => return Ok(Err(refused)),
        };
        call.run(|| call.dry_run())
    })
}

/// A call of `r8filter()`, read from its checked arguments: the table value
/// `x` and its table `h`, the rule, a list of the one `rule()` value as the
/// reader of rules takes it, and the threads of the call.
struct Call {
    x: SEXP,
    h: Held,
    rule: Robj,
    threads: i32,
}

impl Call {
    /// `f` on the call's threads, which the user's interrupt and R's time
    /// limits end where the table is long.
    fn run(
        &self,
        f: impl FnOnce() -> Result<std::result::Result<Robj, Robj>>,
    ) -> Result<std::result::Result<Robj, Robj>> {
        with_threads(self.threads, || crate::interrupt::interruptible(self.x, f))
    }

    /// The 0-based positions of the rows where the rule is true, or the
    /// refusal of a rule with `when`, of one that does not fit the columns, or
    /// of a row where it has no value.
    fn rows(&self) -> std::result::Result<Vec<u32>, Robj> {
        let rule = unsafe { self.rule.get() };
        choose(&self.h, self.x, rule).map_err(|e| {
            let none: [&str; 0] = [];
            not_asked_refusal(e, "rule", IndexPart::Row, &none, self.h.rows as usize, rule)
        })
    }

    /// The call: the rows where the rule is true, gathered on the call's
    /// threads, or the refusal.
    fn filter(&self) -> Result<std::result::Result<Robj, Robj>> {
        let at = match self.rows() {
            Ok(at) => at,
            Err(refused) => return Ok(Err(refused)),
        };
        let h = &self.h;
        let cols: Vec<usize> = (0..h.names.len()).collect();
        let from: Vec<SEXP> = cols.iter().map(|&k| h.column(k)).collect();
        let writes = match crate::strings::writes_for(from.iter().copied())? {
            Ok(w) => w,
            Err(refused) => return Ok(Err(refused)),
        };
        let rows = gather(&from, &at, writes);
        let v = with_columns(
            h,
            &cols,
            at.len() as u64,
            &|i| unsafe { VECTOR_ELT(rows.get(), i as R_xlen_t) },
            None,
        )?;
        Ok(if is_refusal(&v) { Err(v) } else { Ok(v) })
    }

    /// The dry run: every column of `x` kept, and the count of the rows where
    /// the rule is true.
    fn dry_run(&self) -> Result<std::result::Result<Robj, Robj>> {
        let at = match self.rows() {
            Ok(at) => at,
            Err(refused) => return Ok(Err(refused)),
        };
        let (about, _) = about_columns(self.x)?;
        let names = texts_of(unsafe { about[0].get() });
        let types = texts_of(unsafe { about[2].get() });
        let k = names.len();
        let result = List::from_pairs([
            ("name", Robj::from(names.clone())),
            ("from", Robj::from(names)),
            ("type", Robj::from(types)),
            ("replaced", Robj::from(vec![false; k])),
        ]);
        Ok(Ok(list!(
            result = result,
            rows_after = at.len() as f64,
            selections = ()
        )
        .into()))
    }
}

/// The call of `r8filter()` of the checked arguments `argv`, `n` of them in
/// the order of `FILTER.params`, or its refusal, in this order: of `rule`
/// that is not a `rule()` value (`not_rule`), of the options of the threads
/// (`super::call_threads()`), and of `x` that R8 does not hold as a table.
fn read_call(
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
) -> Result<std::result::Result<Call, Robj>> {
    if n != FILTER.params.len() {
        return Err(Error::Other(format!(
            "the body of `r8filter()` takes {} arguments, and received {n}",
            FILTER.params.len()
        )));
    }
    let arg = |k: usize| unsafe { *argv.add(k) as SEXP };
    let (x, rule) = (arg(0), arg(1));
    if !inherits(rule, "r8_rule") {
        let d = WrongKind {
            argument: "rule".to_string(),
            takes: Takes::from_key("rule")
                .ok_or_else(|| Error::Other("no kind of argument `rule`".to_string()))?,
            received: crate::diagnostic::received_of(rule),
        }
        .record(&RSyntax);
        return Ok(Err(refusal(&d)));
    }
    let threads = match call_threads(arg(2))? {
        Ok(t) => t,
        Err(refused) => return Ok(Err(refused)),
    };
    let h = match Held::from_value(x) {
        Ok(h) => h,
        Err(e) => return Ok(Err(not_held_refusal_of(e, "x", x))),
    };
    let rule: Robj = List::from_values([unsafe { Robj::from_sexp(rule) }]).into();
    Ok(Ok(Call {
        x,
        h,
        rule,
        threads,
    }))
}
