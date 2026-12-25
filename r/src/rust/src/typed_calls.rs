//! The calls of typed functions in the expressions of table functions: the
//! host of `rtemis_r8::rules::calc::Functions` in R.
//!
//! The evaluator gives the calls of one function at once, one for each group.
//! A function whose body a package registered as compiled code
//! (`#[r8::function]`, `crate::exports`) is called through that body from
//! here: the cells of each argument of `type_vec(T)` as an R vector, the
//! arguments checked as a call from R checks them, and the result checked
//! against the return type (`crate::signature::CallChecks`); the body runs at
//! most once. A call whose arguments the checks refuse runs through the
//! function's closure, which raises the error of a direct call, and where the
//! body returns an error or a result that the return type refuses, R8's
//! `call_failure()` gives the condition of a direct call. A jump of R that the
//! body's `R8Api.protect` caught is held, the evaluation returns without calling
//! R, and the jump continues once the Rust frames have returned
//! (`crate::interrupt::interruptible_if()`). Each call of a body is a site
//! ([`SITES`]), and an error of R inside the body's `R8Api.protect` becomes
//! the error `calc_call_failed`, which names the column, the function, and the
//! group of the site: R8's C code runs the calls of a batch under one calling
//! handler of R's errors (`r8_with_sites_named()` in `view.c`,
//! `crate::rust_stored::with_sites_named()`), which calls R8's
//! `calc_site_failed()`. The calls of a function whose body is R code run
//! through its closure, in R8's `call_typed_function()`, one loop for the
//! calls of a function, under a calling handler of R's errors: an error of a
//! call raises `calc_call_failed` there, its condition the parent, while the
//! body's frames are on R's stack, so that `traceback()`, `options(error = )`,
//! and the caller's calling handlers see them (`calls_failed()`); the handler
//! first reports the call's place and message to the binding
//! ([`r8_calls_raised()`]), and the jump of the error is held, its failure
//! the call's.
//!
//! R8's functions in R, `call_typed_function()` and `call_failure()`, run as R
//! code runs, inside the scope of a held jump and the `R8Api.protect` of
//! packages ([`call_in_r()`], `crate::rust_stored::eval_holding_jump()`): the
//! handlers of R's conditions and R's restarts around the table function are
//! visible to the body, and R's jump out of the body, such as the user's
//! interrupt, `invokeRestart()` to a restart around the table function, an
//! exiting handler around it, or a `return()` from an enclosing function, is
//! held as a compiled body's is, and continues to its target once the Rust
//! frames have returned. `R_tryEval()`, through which extendr's
//! `Function::call()` evaluates, hides those handlers and restarts and ends
//! every jump at its own top-level context, as an error.

use std::cell::RefCell;
use std::collections::HashMap;
use std::rc::Rc;

use extendr_api::SEXP;
use extendr_api::prelude::*;
use extendr_ffi::{
    INTEGER, LOGICAL, R_GlobalEnv, R_xlen_t, REAL, Rf_allocVector, Rf_lcons, Rf_protect,
    Rf_unprotect, SET_STRING_ELT, SET_VECTOR_ELT, SEXPTYPE, STRING_ELT, VECTOR_ELT,
};
use rtemis_r8::abi::{CallInputs, ERROR, OK, Sexp};
use rtemis_r8::compiled::Snapshot;
use rtemis_r8::diagnostic::host_calls::HostBody;
use rtemis_r8::name::QualifiedName;
use rtemis_r8::name_index::NamesRead;
use rtemis_r8::rules::TypeLookup;
use rtemis_r8::rules::calc::{Argument, Call, CallFailed, CallValue, Data, NotCallValue};

use crate::rust_stored::{Called, eval_holding_jump};
use crate::rview::{attr, inherits, is_null, sexptype, string_elt, xlen};

#[allow(improper_ctypes)]
unsafe extern "C" {
    fn Rf_copyMostAttrib(from: SEXP, to: SEXP);
}

/// The outcome of a report of the calls done to the progress of a map.
pub(crate) enum Reported {
    /// The report ran.
    Done,
    /// R jumped out of the report's R code; the jump is held.
    Held,
    /// The report's R code failed: the condition of its error.
    Failed(Robj),
}

/// The progress of a map, which counts the calls of its typed functions
/// (`crate::progress::Progress`).
pub(crate) trait Report {
    /// Reports `done` calls of `total`, of `columns` expressions, at a report
    /// point of the count.
    fn report(&self, done: u64, total: u64, columns: usize) -> Reported;
}

/// The host of the calls of typed functions in the expressions of a table
/// function: the table's columns, the registered bodies in compiled code, and
/// each function's closure by its qualified name, which R8's
/// `call_typed_function()` calls, giving the values or the condition of an error.
pub(crate) struct RFunctions<'h> {
    names: SEXP,
    /// What the call has read of `names`.
    read: NamesRead<'static>,
    /// Each column found by its name in the call, for its later calls.
    found: RefCell<HashMap<Box<str>, SEXP>>,
    columns: SEXP,
    docs: &'h Snapshot,
    closures: HashMap<String, Robj>,
    /// R8's functions in R ([`callers()`]), among them `call`,
    /// `call_typed_function()`, and `settle`, `call_failure()`, which a call
    /// through a closure looks up.
    callers: &'h Robj,
    /// The progress that takes the calls done, their total, and the columns
    /// computed, or `None` without one.
    report: Option<&'h dyn Report>,
    /// The calls made, their total, one call for each group of each of the
    /// expressions, as in a map, and the report points of their count.
    steps: std::cell::Cell<u64>,
    total: std::cell::Cell<u64>,
    expressions: usize,
    stride: RefCell<rtemis_r8::progress::Stride>,
    /// The condition of the call that is an error.
    pub(crate) failed: RefCell<Option<Robj>>,
    /// The condition of an error of the progress hook.
    pub(crate) hook_failed: RefCell<Option<Robj>>,
    /// Whether R jumped out of a call of R code that R8 holds the jump of: a
    /// compiled body's `R8Api.protect`, R8's functions in R ([`call_in_r()`]),
    /// or the progress hook. The jump is held.
    jumped: std::cell::Cell<bool>,
    /// Whether the jump is the error `calc_call_failed` that R8's
    /// `calls_failed()` raised for a call whose body is R code.
    raised: std::cell::Cell<bool>,
    /// Whether the calls compute the cells that no row gives, a pivot's
    /// aggregate over no rows ([`RFunctions::over_no_rows()`]).
    no_rows: std::cell::Cell<bool>,
    /// The names of the columns that the run computes, one for each
    /// expression, and the place of the expression that runs.
    computed: Vec<Rc<str>>,
    at: std::cell::Cell<usize>,
    /// The table and the key columns whose cells name a group.
    table: SEXP,
    keys: Rc<[String]>,
    /// The calls of each function whose body is R code, in the order of its
    /// first call (`host_calls()`).
    in_r: RefCell<Vec<InR>>,
}

/// The calls of one function whose body is R code, and the places of the
/// expressions that call it, one for each column that `body` counts.
struct InR {
    body: HostBody,
    places: Vec<usize>,
}

/// A call of a compiled body that runs, for the handler of R's errors that
/// names its column and group (`calc_site_failed()`): the column that the call
/// computes, the function, the first row of its group, from 0, and the table
/// and the key columns whose cells name the group.
struct Site {
    column: Rc<str>,
    function: Rc<str>,
    row: Option<u32>,
    table: SEXP,
    keys: Rc<[String]>,
}

thread_local! {
    /// The calls of compiled bodies that run, the innermost last: a body's R
    /// code may compute a column whose expression calls another body.
    static SITES: RefCell<Vec<Site>> = const { RefCell::new(Vec::new()) };
}

/// The place of the innermost call of a compiled body that runs among
/// [`SITES`], or -1 outside a call, for the handler of R's errors of a batch
/// of calls (`batch_site_failed()` in `view.c`).
/// Allocates no R memory and raises no R error.
#[unsafe(no_mangle)]
pub extern "C" fn r8_calc_site() -> std::os::raw::c_int {
    SITES.with(|s| {
        s.try_borrow()
            .ok()
            .and_then(|s| s.len().checked_sub(1))
            .map_or(-1, |at| at as std::os::raw::c_int)
    })
}

/// A call of a typed function's compiled body that runs.
///
/// @param site Integer: The place of the call among the calls that run,
///   which R8's C code gives the handler of R's errors (`r8_calc_site()`).
/// @return `NULL` where no call runs at `site`, or a list of `column`, the
///   name of the column that the call computes, `function`, the qualified
///   name, `first_row`, the first row of the group from 1, or `NULL`, `table`,
///   the table, and `by`, the key columns whose cells name the group.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_call_site(site: i32) -> Robj {
    SITES.with(|s| {
        let s = s.borrow();
        let Some(site) = usize::try_from(site).ok().and_then(|k| s.get(k)) else {
            return ().into();
        };
        let keys: Vec<String> = site.keys.to_vec();
        list!(
            column = site.column.to_string(),
            function = site.function.to_string(),
            first_row = site.row.map(|r| r as i32 + 1),
            table = unsafe { Robj::from_sexp(site.table) },
            by = keys
        )
        .into()
    })
}

thread_local! {
    /// For each loop of calls whose body is R code that runs, the innermost
    /// last, the place from 1 and the message of the call whose error R8's
    /// `calls_failed()` raised, which the loop's caller reads once R returns
    /// ([`RFunctions::through_closure()`]).
    static RAISED: RefCell<Vec<Option<(usize, String)>>> = const { RefCell::new(Vec::new()) };
}

/// Reports that the call at the place `at`, from 1, of the loop `id` failed
/// with the message `message`, before R8's `calls_failed()` raises its error.
///
/// @param id Integer: The loop, from 0, as the site of the loop gives it.
/// @param at Integer: The call's place among the loop's calls, from 1.
/// @param message Character: The message of the call's error.
/// @return `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_calls_raised(id: i32, at: i32, message: &str) {
    RAISED.with(|r| {
        let mut r = r.borrow_mut();
        if let Some(slot) = usize::try_from(id).ok().and_then(|i| r.get_mut(i)) {
            *slot = Some((at.max(1) as usize, message.to_string()));
        }
    });
}

thread_local! {
    /// R8's functions through which a body in Rust calls R, which R8
    /// registers at load (`r8_register_callers()`).
    static CALLERS: RefCell<Option<Robj>> = const { RefCell::new(None) };
}

/// Registers R8's functions through which a body of R8 in Rust calls R: the
/// typed functions of an expression, `call`, `call_typed_function()`, and
/// `settle`, `call_failure()`; `register`, `register_records()`, which
/// registers the record that a function from another session carries; and,
/// for the progress of a map (`crate::progress`), `hook`, `hook_call()`, which
/// calls the progress hook; `say`, `.message()`; `inform`, `r8_inform()`;
/// `unwound`, `progress_unwound()`; `console`, `progress_console()`, the
/// facts from which the binding decides whether the session draws the
/// progress line; `plan`, `plan_of()`; and `facts`, `dispatch_facts()`, the
/// classes of an object.
///
/// @param callers List: The functions, by these names.
/// @return `NULL`.
/// @keywords internal
/// @noRd
#[extendr]
fn r8_register_callers(callers: List) {
    CALLERS.with(|c| *c.borrow_mut() = Some(callers.into()));
}

/// R8's functions that [`r8_register_callers()`] registered, or `NULL`
/// before R8 registers them.
pub(crate) fn callers() -> Robj {
    CALLERS.with(|c| c.borrow().clone().unwrap_or_else(|| ().into()))
}

extendr_module! {
    mod typed_calls;
    fn r8_call_site;
    fn r8_calls_raised;
    fn r8_register_callers;
}

impl<'h> RFunctions<'h> {
    /// The closures of `functions`, a list named by qualified names, over the
    /// columns `columns`, a list whose names are `names`, of a table that `docs` declares;
    /// `callers` holds R8's `call_typed_function()` and `call_failure()`, as
    /// `call` and `settle`, which only a call through a closure looks up
    /// ([`RFunctions::through_closure()`], [`RFunctions::settle_failure()`]);
    /// `report` takes the calls done, or `None`; `computed` holds the names
    /// of the columns computed, one for each expression; and the cells of the
    /// key columns `keys` of the table value `table` name the group of an
    /// error. Expressions that call no typed function, `functions` `NULL`,
    /// take no closure.
    #[allow(clippy::too_many_arguments)]
    pub(crate) fn new(
        names: SEXP,
        columns: SEXP,
        docs: &'h Snapshot,
        functions: &Robj,
        callers: &'h Robj,
        report: Option<&'h dyn Report>,
        computed: &[String],
        table: SEXP,
        keys: &[String],
    ) -> RFunctions<'h> {
        let mut closures = HashMap::new();
        if let Some(Some(l)) = (!functions.is_null()).then(|| functions.as_list()) {
            for (name, f) in l.iter() {
                closures.insert(name.to_string(), f);
            }
        }
        RFunctions {
            names,
            read: NamesRead::new(xlen(names)),
            found: RefCell::default(),
            columns,
            docs,
            closures,
            callers,
            report,
            steps: std::cell::Cell::new(0),
            total: std::cell::Cell::new(0),
            expressions: computed.len(),
            stride: RefCell::new(rtemis_r8::progress::Stride::new()),
            failed: RefCell::new(None),
            hook_failed: RefCell::new(None),
            jumped: std::cell::Cell::new(false),
            raised: std::cell::Cell::new(false),
            no_rows: std::cell::Cell::new(false),
            computed: computed.iter().map(|c| Rc::from(c.as_str())).collect(),
            at: std::cell::Cell::new(0),
            table,
            keys: keys.into(),
            in_r: RefCell::new(Vec::new()),
        }
    }

    /// The calls of the functions whose body is R code, for the message of
    /// their cost (`rtemis_r8::diagnostic::host_calls`), in the order of
    /// their first call.
    pub(crate) fn host_calls(&self) -> Vec<HostBody> {
        self.in_r.borrow().iter().map(|r| r.body.clone()).collect()
    }

    /// Counts `n` calls of the function `name` through its closure, whose
    /// body is R code, among `groups` calls of the expression that runs.
    fn count_in_r(&self, name: &str, n: usize, groups: usize) {
        let at = self.at.get();
        let mut in_r = self.in_r.borrow_mut();
        match in_r.iter_mut().find(|r| r.body.function == name) {
            Some(r) => {
                r.body.calls += n as u64;
                r.body.groups = r.body.groups.max(groups as u64);
                if !r.places.contains(&at) {
                    r.places.push(at);
                    r.body.columns += 1;
                }
            }
            None => in_r.push(InR {
                body: HostBody {
                    function: name.to_string(),
                    calls: n as u64,
                    groups: groups as u64,
                    columns: 1,
                },
                places: vec![at],
            }),
        }
    }

    /// Counts `n` calls, which end at the place `at`; at a report point of
    /// their count, reports the calls done to the progress hook, whose error
    /// stops the calls.
    fn step(&self, n: u64, at: usize) -> std::result::Result<(), CallFailed> {
        let done = self.steps.get() + n;
        self.steps.set(done);
        if !self.stride.borrow_mut().advance_to(done) {
            return Ok(());
        }
        let Some(report) = self.report else {
            return Ok(());
        };
        let total = self.total.get().max(done);
        let out = match report.report(done, total, self.expressions) {
            Reported::Done => return Ok(()),
            Reported::Held => {
                self.jumped.set(true);
                return Err(CallFailed {
                    at,
                    message: "R jumped inside the progress hook".to_string(),
                });
            }
            Reported::Failed(out) => out,
        };
        let message = if out.is_string() {
            out.as_str().unwrap_or_default().to_string()
        } else {
            crate::rview::element(&out, "message")
                .as_str()
                .map(str::to_string)
                .unwrap_or_default()
        };
        *self.hook_failed.borrow_mut() = Some(out);
        Err(CallFailed {
            at,
            message: format!("the progress hook: {message}"),
        })
    }

    /// Whether R jumped out of a call of a typed function, of its compiled
    /// body or of its R code, or of the progress hook; the jump is held until
    /// the Rust frames have returned, and nothing calls R before then.
    pub(crate) fn has_jumped(&self) -> bool {
        self.jumped.get()
    }

    /// Whether the held jump is the error `calc_call_failed` of a call whose
    /// body is R code, which R raised where the call failed: the call is the
    /// failure that the evaluator records.
    pub(crate) fn has_raised(&self) -> bool {
        self.raised.get()
    }

    /// Marks the calls that follow as the computation over no rows, whose
    /// error names the call over no rows.
    pub(crate) fn over_no_rows(&self) {
        self.no_rows.set(true);
    }

    /// The column `name` of the table, found among the names once in the
    /// call, the first ones each by the address of its string
    /// ([`crate::rview::name_position()`]), so that a call that reads few
    /// columns reads no other name, and the others among the names, read once.
    fn column(&self, name: &str) -> std::result::Result<SEXP, String> {
        if let Some(x) = self.found.borrow().get(name) {
            return Ok(*x);
        }
        let scan = |n: &str| crate::rview::name_position(self.names, n);
        let name_at = |i| string_elt(self.names, i).unwrap_or_default();
        let k = self
            .read
            .find(name, scan, name_at)
            .ok_or_else(|| format!("`{name}` is not a column of the table"))?;
        let x = unsafe { VECTOR_ELT(self.columns, k as R_xlen_t) };
        self.found.borrow_mut().insert(name.into(), x);
        Ok(x)
    }
}

/// The cells of the vector `x` in the rows `rows`, with the attributes of `x`
/// but its names and dimensions, such as the levels of a factor and the time
/// zone of a date-time; unprotected.
fn rows_of(x: SEXP, rows: &[u32]) -> std::result::Result<SEXP, String> {
    let t = sexptype(x);
    if !matches!(
        t,
        SEXPTYPE::REALSXP | SEXPTYPE::INTSXP | SEXPTYPE::LGLSXP | SEXPTYPE::STRSXP
    ) {
        return Err("a column of a call holds logicals, numbers, or strings".to_string());
    }
    unsafe {
        let out = Rf_protect(Rf_allocVector(t, rows.len() as R_xlen_t));
        // The cells in place where R holds them as one array, and through R's
        // accessors otherwise.
        match t {
            SEXPTYPE::REALSXP => copy_rows(x, rows, REAL(out), |x, r| extendr_ffi::REAL_ELT(x, r)),
            SEXPTYPE::INTSXP => {
                copy_rows(x, rows, INTEGER(out), |x, r| extendr_ffi::INTEGER_ELT(x, r))
            }
            SEXPTYPE::LGLSXP => {
                copy_rows(x, rows, LOGICAL(out), |x, r| extendr_ffi::LOGICAL_ELT(x, r))
            }
            _ => {
                for (i, &r) in rows.iter().enumerate() {
                    SET_STRING_ELT(out, i as R_xlen_t, STRING_ELT(x, r as R_xlen_t));
                }
            }
        }
        Rf_copyMostAttrib(x, out);
        Rf_unprotect(1);
        Ok(out)
    }
}

/// Copies the elements `rows` of `x` to `to`.
///
/// # Safety
///
/// `to` holds `rows.len()` elements, and every row is an element of `x`.
unsafe fn copy_rows<T: Copy>(
    x: SEXP,
    rows: &[u32],
    to: *mut T,
    element: impl Fn(SEXP, R_xlen_t) -> T,
) {
    let to = unsafe { crate::rview::slice_mut(to, rows.len()) };
    match crate::rview::data::<T>(x) {
        Some(from) => {
            for (t, &r) in to.iter_mut().zip(rows) {
                *t = from[r as usize];
            }
        }
        None => {
            for (t, &r) in to.iter_mut().zip(rows) {
                *t = element(x, r as R_xlen_t);
            }
        }
    }
}

/// The cells of `data` in the rows `rows`, as an R vector; a date-time is a
/// `POSIXct` whose `tzone` is `zone`, the zone that the core fixed for the
/// cells, `""` where it is unset.
fn cells_of(data: &Data, rows: &[u32], zone: Option<&str>) -> Robj {
    let at = |r: &u32| *r as usize;
    match data {
        Data::Logical(v) => Logicals::from_values(rows.iter().map(|r| match v[at(r)] {
            Some(true) => Rbool::true_value(),
            Some(false) => Rbool::false_value(),
            None => Rbool::na_value(),
        }))
        .into(),
        Data::Integer(v) => {
            Integers::from_values(rows.iter().map(|r| v[at(r)].map_or(Rint::na(), Rint::from)))
                .into()
        }
        Data::Double(v) => Doubles::from_values(rows.iter().map(|r| Rfloat::from(v[at(r)]))).into(),
        Data::Character(v) => Strings::from_values(rows.iter().map(|r| match &v[at(r)] {
            Some(t) => Rstr::from(t.as_str()),
            None => Rstr::na(),
        }))
        .into(),
        Data::Date(v) => {
            let mut d: Robj = Doubles::from_values(
                rows.iter()
                    .map(|r| v[at(r)].map_or(Rfloat::na(), |t| Rfloat::from(t as f64))),
            )
            .into();
            let _ = d.set_class(["Date"]);
            d
        }
        Data::DateTime(v) => {
            let mut d: Robj = Doubles::from_values(
                rows.iter()
                    .map(|r| v[at(r)].map_or(Rfloat::na(), |t| Rfloat::from(t as f64 / 1e6))),
            )
            .into();
            let _ = d.set_class(["POSIXct", "POSIXt"]);
            let _ = d.set_attrib("tzone", zone.unwrap_or(""));
            d
        }
        Data::Civil(v) => {
            let mut d: Robj = Doubles::from_values(
                rows.iter()
                    .map(|r| v[at(r)].map_or(Rfloat::na(), |t| Rfloat::from(t as f64))),
            )
            .into();
            let _ = d.set_class(["r8_civil_datetime"]);
            d
        }
    }
}

/// A constant of a call as an R value: an integer for an integer constant, a
/// double for a double, and `NA` for `null`.
fn constant_of(c: &rtemis_r8::ir::Logic) -> std::result::Result<Robj, String> {
    use rtemis_r8::ir::Logic;
    Ok(match c {
        Logic::Null => Robj::from(Rbool::na_value()),
        Logic::Bool(b) => Robj::from(*b),
        Logic::String(t) => Robj::from(&**t),
        Logic::Integer(i) => Robj::from(*i),
        Logic::Double(x) => Robj::from(x.get()),
        _ => return Err("a constant of a call is one value".to_string()),
    })
}

/// The value that a call gives, one element of a vector.
fn call_value(s: SEXP) -> std::result::Result<CallValue, String> {
    use CallValue as V;
    // `NULL` is the absent value of a return type of `optional()`.
    if is_null(s) {
        return Ok(V::Missing);
    }
    if xlen(s) != 1 {
        return Err(NotCallValue::Count(xlen(s)).to_string());
    }
    unsafe {
        let real = |s: SEXP| match sexptype(s) {
            SEXPTYPE::REALSXP => Some(extendr_ffi::REAL_ELT(s, 0)).filter(|x| !x.is_nan()),
            SEXPTYPE::INTSXP => Some(extendr_ffi::INTEGER_ELT(s, 0))
                .filter(|&i| i != extendr_ffi::R_NaInt)
                .map(f64::from),
            _ => None,
        };
        // A factor, a date, a date-time, and a civil date-time carry a class;
        // a value without one is of its storage type.
        let classed = !is_null(attr(s, crate::rview::sym_class()));
        if classed && inherits(s, "factor") {
            let code = extendr_ffi::INTEGER_ELT(s, 0);
            if code == extendr_ffi::R_NaInt {
                return Ok(V::Missing);
            }
            return string_elt(attr(s, crate::rview::sym_levels()), (code - 1) as usize)
                .map(|t| V::Text(t.into_owned()))
                .ok_or_else(|| "the factor's code is outside its levels".to_string());
        }
        if classed && inherits(s, "Date") {
            return Ok(real(s).map_or(V::Missing, |d| V::Date(d.floor() as i64)));
        }
        if classed && inherits(s, "POSIXct") {
            return Ok(real(s).map_or(V::Missing, |t| {
                V::DateTime(rtemis_r8::access::micros_nearest(t))
            }));
        }
        // A civil date-time is whole microseconds (`r8_civil_datetime`).
        if classed && inherits(s, "r8_civil_datetime") {
            return match real(s) {
                None => Ok(V::Missing),
                Some(m) if m.fract() == 0.0 => Ok(V::Civil(m as i64)),
                Some(m) => Err(NotCallValue::CivilFraction(m).to_string()),
            };
        }
        Ok(match sexptype(s) {
            // A `NaN` other than R's missing double is a number, which a
            // return type that admits `NaN` gives to the table.
            SEXPTYPE::REALSXP => match extendr_ffi::REAL_ELT(s, 0) {
                x if rtemis_r8::access::is_na_real(x) => V::Missing,
                x => V::Number(x),
            },
            SEXPTYPE::INTSXP => real(s).map_or(V::Missing, V::Number),
            SEXPTYPE::LGLSXP => match extendr_ffi::LOGICAL_ELT(s, 0) {
                b if b == extendr_ffi::R_NaInt => V::Missing,
                b => V::Logical(b != 0),
            },
            SEXPTYPE::STRSXP => string_elt(s, 0).map_or(V::Missing, |t| V::Text(t.into_owned())),
            _ => return Err(NotCallValue::Kind.to_string()),
        })
    }
}

/// How the calls through a compiled body end.
enum Native {
    /// Every call gave its value.
    Done,
    /// The arguments of the call after those that gave their values did not
    /// pass their checks; the body has not run.
    Refused,
    /// The body of that call returned an error or a result that the return
    /// type refuses.
    Failed(Settle),
    /// The body's `R8Api.protect` caught a jump of R, which is held.
    Jumped,
    /// No package registered a compiled body of the function, or the body
    /// takes other parameters than the call gives.
    Absent,
}

/// What a body that failed returned, for the condition of a direct call.
enum Settle {
    /// An error or a panic of the body, by the core's record of it
    /// (`rtemis_r8::abi::Error::refusal()`), or the record of a codec's
    /// refusal of a parameter's default.
    Compiled(Box<rtemis_r8::diagnostic::Diagnostic>),
    /// A result that the return type or a guarantee refuses: its problems, or the text of an
    /// error of the check.
    Result(Robj),
    /// `R8_UNWIND` without a caught jump.
    Unwound,
}

/// The call of `f`, one of R8's functions in R, with `args`, evaluated as R
/// code evaluates it (`crate::rust_stored::eval_holding_jump()`): the R code
/// that it runs sees the handlers of R's conditions and R's restarts around
/// the table function, and R's jump out of it is held until the Rust frames
/// have returned (`Called::Held`).
fn call_in_r(f: &Function, args: Pairlist) -> Called {
    let call = unsafe { Robj::from_sexp(Rf_lcons(f.get(), args.get())) };
    eval_holding_jump(unsafe { call.get() }, unsafe { R_GlobalEnv })
}

/// The value of `f(x)`, one of R8's functions in R at an object that the call
/// quotes, or `NULL` where R left the call, whose jump is held.
pub(crate) fn call_quoted(f: &Robj, x: SEXP) -> Robj {
    let x = unsafe { Robj::from_sexp(x) };
    let x = lang!("quote", x);
    match f.as_function().map(|f| call_in_r(&f, pairlist!(x))) {
        Some(Called::Value(v)) => unsafe { Robj::from_sexp(v) },
        _ => ().into(),
    }
}

/// The most calls of a function whose body is R code that one call of R8's
/// `call_typed_function()` runs.
const R_CHUNK: usize = 1024;

/// What an argument of the calls of a compiled body is: the cells of a
/// column, cells that the evaluator computed, or the same value in every
/// call, a constant or a default.
#[derive(Clone, Copy)]
enum Given {
    Column(SEXP),
    Cells,
    Fixed,
}

/// The checks of the calls of a closure that receives checked arguments: the
/// function's checks (`CallChecks::passes()`), the place of each forced
/// parameter among the parameters that the calls give, and a list that holds
/// a call's forced arguments while the checks read them.
struct Prechecks {
    checks: crate::signature::CallChecks,
    at: Vec<usize>,
    probe: Robj,
}

impl Prechecks {
    /// Whether the arguments of the call at the place `k` in `args`, a list of
    /// the arguments of each parameter, pass.
    fn passes(&self, args: SEXP, k: usize) -> bool {
        let probe = unsafe { self.probe.get() };
        for (i, &j) in self.at.iter().enumerate() {
            unsafe {
                let v = VECTOR_ELT(VECTOR_ELT(args, j as R_xlen_t), k as R_xlen_t);
                SET_VECTOR_ELT(probe, i as R_xlen_t, v);
            }
        }
        self.checks.passes(probe)
    }
}

impl RFunctions<'_> {
    /// The values of the calls `calls` of the function `name` through its
    /// closure, whose places start at `offset`. R8's `call_typed_function()`
    /// runs the calls, whose arguments it reads from a list for each
    /// parameter that the calls give, with each call's argument at the call's
    /// place. A call whose typed arguments pass their types as they are and
    /// the function's rules (`Prechecks`) runs the closure that receives
    /// checked arguments; another runs the function, which checks its
    /// arguments. The calls are those of one place of an expression, which
    /// give the same parameters. `call_typed_function()` runs through
    /// [`call_in_r()`], so a jump of R out of the calls is held: the error of
    /// a call, which R8's `calls_failed()` raises in place as
    /// `calc_call_failed` with the facts of the site that this function
    /// passes, is the failure of that call, and any other jump the failure of
    /// the first.
    fn through_closure(
        &self,
        name: &str,
        calls: &[Call<'_>],
        offset: usize,
    ) -> std::result::Result<Vec<CallValue>, CallFailed> {
        let fail = |at: usize, message: String| CallFailed {
            at: offset + at,
            message,
        };
        let caller = crate::rview::element(self.callers, "call").as_function();
        let (Some(f), Some(caller)) = (self.closures.get(name), caller) else {
            return Err(fail(
                0,
                format!("`{name}()` is not a function of the expression"),
            ));
        };
        let Some(first) = calls.first() else {
            return Ok(Vec::new());
        };
        // The closure evaluates the defaults that it declares.
        let given = |a: &Argument<'_>| !matches!(a, Argument::Default(_) | Argument::Decided);
        let params: Vec<&str> = first
            .iter()
            .filter(|(_, a)| given(a))
            .map(|(p, _)| *p)
            .collect();
        let m = calls.len();
        // Each list is protected while its `Robj` lives, and each element
        // from its assignment to its list.
        let alloc =
            |t: SEXPTYPE, n: usize| unsafe { Robj::from_sexp(Rf_allocVector(t, n as R_xlen_t)) };
        let mut args = alloc(SEXPTYPE::VECSXP, params.len());
        for j in 0..params.len() {
            unsafe {
                let place = Rf_allocVector(SEXPTYPE::VECSXP, m as R_xlen_t);
                SET_VECTOR_ELT(args.get(), j as R_xlen_t, place);
            }
        }
        args.set_names(&params)
            .map_err(|e| fail(0, e.to_string()))?;
        let checked = alloc(SEXPTYPE::LGLSXP, m);
        // The first row of each call's group, from 1, for the error of the
        // call: `NA` for a call that reads no cells.
        let rows = alloc(SEXPTYPE::INTSXP, m);
        let prechecks = self.prechecks(name, f, &params);
        for (k, call) in calls.iter().enumerate() {
            let first = call.iter().find_map(|(_, a)| match a {
                Argument::Column { rows, .. } | Argument::Cells { rows, .. } => {
                    rows.first().copied()
                }
                _ => None,
            });
            unsafe {
                *INTEGER(rows.get()).add(k) = first.map_or(i32::MIN, |r| r as i32 + 1);
            }
            let mut j = 0;
            for (p, a) in call.iter().filter(|(_, a)| given(a)) {
                if params.get(j) != Some(p) {
                    break;
                }
                let place = unsafe { VECTOR_ELT(args.get(), j as R_xlen_t) };
                let set = |v: SEXP| unsafe { SET_VECTOR_ELT(place, k as R_xlen_t, v) };
                match a {
                    Argument::Column { name, rows } => {
                        let x = self.column(name).map_err(|m| fail(k, m))?;
                        set(rows_of(x, rows).map_err(|m| fail(k, m))?);
                    }
                    Argument::Cells { data, rows, zone } => {
                        set(unsafe { cells_of(data, rows, *zone).get() });
                    }
                    Argument::Constant(c) => {
                        set(unsafe { constant_of(c).map_err(|m| fail(k, m))?.get() });
                    }
                    Argument::Default(_) | Argument::Decided => {}
                }
                j += 1;
            }
            if j != params.len() || call.iter().filter(|(_, a)| given(a)).count() != j {
                return Err(fail(
                    k,
                    "the calls of one place of an expression give the same parameters".to_string(),
                ));
            }
            let pass = prechecks
                .as_ref()
                .is_some_and(|p| p.passes(unsafe { args.get() }, k));
            unsafe { *LOGICAL(checked.get()).add(k) = i32::from(pass) };
        }
        // The site of the calls, for the error of a call (`calls_failed()`):
        // its slot among the loops that run, the column, the function, the
        // table and the key columns that name a group, the first rows, and
        // whether the calls are over no rows.
        let id = RAISED.with(|r| {
            let mut r = r.borrow_mut();
            r.push(None);
            r.len() - 1
        });
        let column = self
            .computed
            .get(self.at.get())
            .map_or_else(String::new, |c| c.to_string());
        let site: Robj = list!(
            id = id as i32,
            column = column,
            function = name,
            table = unsafe { Robj::from_sexp(self.table) },
            by = self.keys.to_vec(),
            rows = rows,
            no_rows = self.no_rows.get()
        )
        .into();
        let called = call_in_r(&caller, pairlist!(f.clone(), args, checked, site));
        // The slot of these calls, after those of loops inside them, which
        // took theirs.
        let raised = RAISED.with(|r| {
            let mut r = r.borrow_mut();
            r.truncate(id + 1);
            r.pop().flatten()
        });
        let out = match called {
            Called::Value(v) => unsafe { Robj::from_sexp(v) },
            Called::Held => {
                self.jumped.set(true);
                return Err(match raised {
                    Some((at, message)) => {
                        self.raised.set(true);
                        fail(at - 1, message)
                    }
                    None => fail(0, "R jumped inside the calls".to_string()),
                });
            }
            Called::Failed(m) => return Err(fail(0, format!("the calls did not run: {m}"))),
        };
        let values = unsafe { out.get() };
        if sexptype(values) != SEXPTYPE::VECSXP || xlen(values) != m {
            return Err(fail(
                0,
                "the calls gave no list of their values".to_string(),
            ));
        }
        (0..m)
            .map(|k| {
                call_value(unsafe { VECTOR_ELT(values, k as R_xlen_t) }).map_err(|m| fail(k, m))
            })
            .collect()
    }

    /// The checks of the calls of `f`, the function `name`, through its
    /// closure that receives checked arguments (the attribute
    /// `r8_prechecked`), where it has one and the calls give each of its
    /// forced parameters among `params`; `None` otherwise.
    fn prechecks(&self, name: &str, f: &Robj, params: &[&str]) -> Option<Prechecks> {
        let prechecked = std::ffi::CString::new("r8_prechecked").ok()?;
        let qname = std::ffi::CString::new(name).ok()?;
        let (has, key) = unsafe {
            let a = extendr_ffi::Rf_install(prechecked.as_ptr());
            (
                !is_null(attr(f.get(), a)),
                extendr_ffi::Rf_install(qname.as_ptr()),
            )
        };
        if !has {
            return None;
        }
        // A closure of another declaration runs its own check, which
        // refuses it.
        let checks = crate::signature::call_checks(key).filter(|c| c.are_of(unsafe { f.get() }))?;
        let at = checks
            .forced_names()
            .iter()
            .map(|n| params.iter().position(|p| p == n))
            .collect::<Option<Vec<usize>>>()?;
        let probe =
            unsafe { Robj::from_sexp(Rf_allocVector(SEXPTYPE::VECSXP, at.len() as R_xlen_t)) };
        Some(Prechecks { checks, at, probe })
    }

    /// The values of the calls `calls` of `function` through the compiled
    /// body that its package registered, appended to `out`, whose length is
    /// the place of the first call, until a call that its checks or the body
    /// refuse.
    fn through_body(
        &self,
        function: &QualifiedName,
        calls: &[Call<'_>],
        out: &mut Vec<CallValue>,
    ) -> std::result::Result<Native, CallFailed> {
        let offset = out.len();
        let Ok(qname) = std::ffi::CString::new(function.to_string()) else {
            return Ok(Native::Absent);
        };
        // A body is registered by the symbol of the function's qualified name.
        let key = unsafe { extendr_ffi::Rf_install(qname.as_ptr()) };
        let (Some((body, n)), Some(checks), Some(def)) = (
            crate::exports::native_body(key),
            crate::signature::call_checks(key),
            self.docs.function_of(function),
        ) else {
            return Ok(Native::Absent);
        };
        // A closure of another declaration runs its own check, which
        // refuses it.
        let closure = self.closures.get(&function.to_string());
        if closure.is_some_and(|f| !checks.are_of(unsafe { f.get() })) {
            return Ok(Native::Absent);
        }
        let Some(first) = calls.first() else {
            return Ok(Native::Done);
        };
        // Every parameter is typed, in the order of the declaration, which
        // the body takes.
        if n != def.params.len()
            || checks.forced_count() != n
            || first.len() != n
            || first
                .iter()
                .zip(&def.params)
                .any(|((p, _), d)| *p != d.name())
        {
            return Ok(Native::Absent);
        }
        let fail = |at: usize, message: String| CallFailed {
            at: offset + at,
            message,
        };
        // Two lists, protected while `kept` lives: `fixed`, the constants and
        // defaults, the same for every call, and `list`, the arguments of a
        // call, then its result.
        let kept: [Robj; 2] = unsafe {
            [
                Robj::from_sexp(Rf_allocVector(SEXPTYPE::VECSXP, n as R_xlen_t)),
                Robj::from_sexp(Rf_allocVector(SEXPTYPE::VECSXP, n as R_xlen_t + 2)),
            ]
        };
        let (fixed, list) = unsafe { (kept[0].get(), kept[1].get()) };
        if checks.ensures() {
            // The guarantees read the arguments by name.
            let names = checks.forced_names();
            let mut names: Vec<&str> = names.iter().map(String::as_str).collect();
            names.resize(n + 2, "");
            unsafe {
                let names = extendr_ffi::Rf_protect(crate::value::strings(&names));
                extendr_ffi::Rf_setAttrib(list, extendr_ffi::R_NamesSymbol, names);
                extendr_ffi::Rf_unprotect(1);
            }
        }
        let mut given = Vec::with_capacity(n);
        for (i, (_, a)) in first.iter().enumerate() {
            given.push(match a {
                Argument::Column { name, .. } => {
                    Given::Column(self.column(name).map_err(|m| fail(0, m))?)
                }
                Argument::Cells { .. } => Given::Cells,
                Argument::Constant(c) => {
                    let v = constant_of(c).map_err(|m| fail(0, m))?;
                    unsafe { SET_VECTOR_ELT(fixed, i as R_xlen_t, v.get()) };
                    Given::Fixed
                }
                // The list holds `NULL`, which the body receives.
                Argument::Decided => Given::Fixed,
                Argument::Default(d) => {
                    let Some(ty) = def.params[i].ty() else {
                        return Ok(Native::Absent);
                    };
                    // A Rust-stored default reaches the body only through a
                    // declaration's IR, since `arg()` takes a constant or
                    // `NULL`; its codec's refusal fails the call as the
                    // body's error does.
                    let v = match crate::literal::decode(d, ty, self.docs) {
                        Ok(v) => v,
                        Err(crate::literal::DecodeError::Codec(d)) => {
                            return Ok(Native::Failed(Settle::Compiled(d)));
                        }
                        Err(crate::literal::DecodeError::Error(e)) => {
                            return Err(fail(0, e.to_string()));
                        }
                    };
                    unsafe { SET_VECTOR_ELT(fixed, i as R_xlen_t, v.get()) };
                    Given::Fixed
                }
            });
        }
        let inputs = CallInputs {
            size: std::mem::size_of::<CallInputs>() as u32,
            flags: 0,
            seed: 0,
        };
        // The body fills the report only when it returns an error.
        let mut err = crate::rust_stored::blank();
        let mut argv: Vec<Sexp> = vec![std::ptr::null_mut(); n];
        let function_name: Rc<str> = Rc::from(function.to_string().as_str());
        let column = self
            .computed
            .get(self.at.get())
            .cloned()
            .unwrap_or_else(|| Rc::from(""));
        for (k, args) in calls.iter().enumerate() {
            rtemis_r8::progress::tick();
            for (i, (_, a)) in args.iter().enumerate() {
                let v = match (given[i], a) {
                    (Given::Column(x), Argument::Column { rows, .. }) => {
                        rows_of(x, rows).map_err(|m| fail(k, m))?
                    }
                    (Given::Cells, Argument::Cells { data, rows, zone }) => {
                        let v = cells_of(data, rows, *zone);
                        unsafe { SET_VECTOR_ELT(list, i as R_xlen_t, v.get()) };
                        continue;
                    }
                    (Given::Fixed, _) => unsafe { VECTOR_ELT(fixed, i as R_xlen_t) },
                    _ => return Ok(Native::Refused),
                };
                unsafe { SET_VECTOR_ELT(list, i as R_xlen_t, v) };
            }
            if !checks.arguments(list) {
                return Ok(Native::Refused);
            }
            // The function's closure raises the refusal of its guarantees at the
            // entry, as it does that of its arguments.
            let Ok(entered) = checks.enter(list) else {
                return Ok(Native::Refused);
            };
            for (i, a) in argv.iter_mut().enumerate() {
                *a = unsafe { VECTOR_ELT(list, i as R_xlen_t) }.cast();
            }
            let row = args.iter().find_map(|(_, a)| match a {
                Argument::Column { rows, .. } | Argument::Cells { rows, .. } => {
                    rows.first().copied()
                }
                _ => None,
            });
            SITES.with(|s| {
                s.borrow_mut().push(Site {
                    column: column.clone(),
                    function: function_name.clone(),
                    row,
                    table: self.table,
                    keys: self.keys.clone(),
                })
            });
            let mut result: Sexp = unsafe { extendr_ffi::R_NilValue }.cast();
            let status = crate::rust_stored::in_scope(
                || unsafe { body(&inputs, argv.as_ptr(), n, &mut result, &mut err) },
                || {},
            );
            if status == OK {
                unsafe { SET_VECTOR_ELT(list, n as R_xlen_t, result.cast()) };
            }
            let held = crate::rust_stored::is_jump_held();
            SITES.with(|s| s.borrow_mut().pop());
            // A held jump continues whatever the body returned, and nothing
            // calls R before it does.
            if held {
                self.jumped.set(true);
                return Ok(Native::Jumped);
            }
            match status {
                OK => {}
                ERROR => {
                    let d = err.refusal(&rtemis_r8::problem::RSyntax);
                    return Ok(Native::Failed(Settle::Compiled(Box::new(d))));
                }
                _ => return Ok(Native::Failed(Settle::Unwound)),
            }
            if let Err(problems) = checks.result(list, n) {
                return Ok(Native::Failed(Settle::Result(problems)));
            }
            if let Some(call) = &entered {
                let value = unsafe { VECTOR_ELT(list, n as R_xlen_t) };
                let problems = call.check(value);
                if let Some(problems) = problems.map_err(|e| fail(k, e.to_string()))? {
                    return Ok(Native::Failed(Settle::Result(problems)));
                }
            }
            let v =
                call_value(unsafe { VECTOR_ELT(list, n as R_xlen_t) }).map_err(|m| fail(k, m))?;
            out.push(v);
            self.step(1, offset + k + 1)?;
        }
        Ok(Native::Done)
    }

    /// The condition of a direct call of `function` whose body failed as
    /// `settle` says, by R8's `call_failure()`, as the failure of the call at
    /// the place `at`; a jump of R out of `call_failure()`, such as the user's
    /// interrupt, is held ([`call_in_r()`]).
    fn settle_failure(&self, function: &QualifiedName, settle: Settle, at: usize) -> CallFailed {
        let name = function.to_string();
        let fail = |message: String| CallFailed { at, message };
        let settle_fn = crate::rview::element(self.callers, "settle").as_function();
        let (Some(_), Some(settle_fn)) = (self.closures.get(&name), settle_fn) else {
            return fail(format!("`{name}()` is not a function of the expression"));
        };
        let (kind, payload): (&str, Robj) = match settle {
            Settle::Compiled(d) => ("compiled", crate::diagnostic::record_r(&d).into()),
            Settle::Result(problems) => ("result", problems),
            Settle::Unwound => {
                let check = rtemis_r8::diagnostic::tables::Check::Unwound;
                let s = rtemis_r8::problem::RSyntax;
                let d = rtemis_r8::diagnostic::tables::Internal::record_of(&check, &s);
                ("unwound", crate::diagnostic::record_r(&d).into())
            }
        };
        let out = match call_in_r(&settle_fn, pairlist!(name.as_str(), kind, payload)) {
            Called::Value(v) => unsafe { Robj::from_sexp(v) },
            Called::Held => {
                self.jumped.set(true);
                return fail("R jumped inside R8's call_failure()".to_string());
            }
            Called::Failed(m) => return fail(format!("R8's call_failure() did not run: {m}")),
        };
        let message = crate::rview::element(&out, "message")
            .as_str()
            .map(str::to_string)
            .unwrap_or_default();
        *self.failed.borrow_mut() = Some(out);
        fail(message)
    }
}

impl rtemis_r8::rules::calc::Functions for RFunctions<'_> {
    fn call(
        &self,
        function: &QualifiedName,
        calls: &[Call<'_>],
    ) -> std::result::Result<Vec<CallValue>, CallFailed> {
        let name = function.to_string();
        if self.total.get() == 0 {
            self.total.set((self.expressions * calls.len()) as u64);
        }
        let mut out = Vec::with_capacity(calls.len());
        while out.len() < calls.len() {
            let k = out.len();
            // The calls of a compiled body are at the place after the calls
            // that run.
            let site = SITES.with(|s| s.borrow().len());
            let native = crate::rust_stored::with_sites_named(site, || {
                self.through_body(function, &calls[k..], &mut out)
            });
            match native? {
                Native::Done => {}
                // The closure, in which the body does not run either, raises
                // the error of a direct call, or, where it admits what the
                // checks here refuse, gives the value.
                Native::Refused => {
                    let at = out.len();
                    out.extend(self.through_closure(&name, &calls[at..=at], at)?);
                    self.step(1, at + 1)?;
                }
                Native::Failed(settle) => {
                    return Err(self.settle_failure(function, settle, out.len()));
                }
                Native::Jumped => {
                    return Err(CallFailed {
                        at: out.len(),
                        message: "R jumped inside the compiled body".to_string(),
                    });
                }
                // The calls run in R, which checks the user's interrupt itself,
                // in chunks of at most `R_CHUNK` calls, whose arguments R's
                // collector reclaims young; with a progress hook, in chunks that
                // also end at the report points.
                Native::Absent => {
                    let mut at = k;
                    while at < calls.len() {
                        let n = match self.report {
                            None => calls.len() - at,
                            Some(_) => {
                                usize::try_from(self.stride.borrow().remaining(self.steps.get()))
                                    .unwrap_or(usize::MAX)
                                    .min(calls.len() - at)
                            }
                        }
                        .min(R_CHUNK);
                        out.extend(self.through_closure(&name, &calls[at..at + n], at)?);
                        self.count_in_r(&name, n, calls.len());
                        at += n;
                        self.step(n as u64, at)?;
                    }
                }
            }
        }
        Ok(out)
    }

    fn expression(&self, at: usize) {
        self.at.set(at);
    }
}
