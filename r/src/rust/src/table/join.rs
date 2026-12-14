//! The join of two table values, `r8join()`, and the as-of and the overlap
//! join, `r8join_asof()` and `r8join_overlap()`: the core decides the rows,
//! the columns, the result's type and metadata, and the rules
//! (`rtemis_r8::table::join`); this module reads the two values and the
//! call's arguments, gathers the cells, and makes the value. The dry run of a
//! join, `r8dry_run(r8join(...))`, converts the core's description of the
//! result, and its plan, `r8explain(r8join(...))`, the core's plan. While
//! `r8bench()` collects plans, a join runs the core traced and records its
//! plan with the times of its stages (`crate::bench`).
//!
//! spec: R8/joins#the-result, R8/joins#the-dry-run, R8/joins#the-plan,
//! R8/joins#ordered-joins

use extendr_api::SEXP;
use extendr_api::prelude::*;
use extendr_api::{Error, Result};
use extendr_ffi::{
    INTEGER, INTEGER_ELT, LOGICAL, LOGICAL_ELT, R_xlen_t, REAL, REAL_ELT, Rf_coerceVector,
    Rf_protect, Rf_unprotect, SET_STRING_ELT, SEXPTYPE, STRING_ELT, VECTOR_ELT,
};
use rtemis_r8::diagnostic::Diagnostic;
use rtemis_r8::ir::TypeDef;
use rtemis_r8::plan::Status;
use rtemis_r8::plan::trace::{finish, stamp, stamp_core};
use rtemis_r8::problem::RSyntax;
use rtemis_r8::rules::TypeLookup;
use rtemis_r8::table::NONE;
use rtemis_r8::table::extract::ExtractCall;
use rtemis_r8::table::join::plan::failed_plan;
use rtemis_r8::table::join::{
    AsOf, Bounds, DurationUnit, How, Join, JoinChanges, JoinRefusal, Joined, MaxDistance,
    MustMatch, Ordered, Overlap, PlanCall, Relationship, SearchDirection, Source,
};

use super::gather::{gather_rows, missing_fill};
use super::{
    Held, internal, not_held_refusal_of, raven, refusal, threads, value_of, with_columns,
    with_threads,
};
use crate::rview::{RView, is_null, sexptype, strings};

/// The parameters of a join in the order of its declaration: `x`, `y`, the
/// join's own required parameters, which precede `...` in R, the keys, the
/// join's own optional parameters, and the parameters that every join takes.
macro_rules! join_params {
    ([$($positional:literal),*], [$($own:literal),*]) => {
        &[
            "x",
            "y",
            $($positional,)*
            "by",
            "by_y",
            $($own,)*
            "how",
            "relationship",
            "must_match",
            "suffix_y",
            "n_threads",
            "verbosity",
        ]
    };
}

/// The function of a join's bodies: `r8join()`.
const PLAIN: usize = 0;
/// `r8join_asof()`.
const ASOF: usize = 1;
/// `r8join_overlap()`.
const OVERLAP: usize = 2;

/// The row of `r8join()` among R8's functions whose bodies are in Rust
/// (`crate::exports::r8_register_own()`): its body, which the routine `native`
/// calls with the checked arguments, and the bodies of its dry run and its
/// plan, which its companions call through the routine `companion`; the three
/// read the call alike (`read_own_call()`).
pub(crate) const JOIN: crate::exports::Own = crate::exports::Own {
    name: "R8::join",
    params: join_params!([], []),
    body: join_body::<PLAIN>,
    dry_run: Some(join_dry_run_body::<PLAIN>),
    explain: Some(join_explain_body::<PLAIN>),
    generic: None,
};

/// The row of `r8join_asof()`, as [`JOIN`].
pub(crate) const JOIN_ASOF: crate::exports::Own = crate::exports::Own {
    name: "R8::join_asof",
    params: join_params!(
        ["asof"],
        [
            "asof_y",
            "search_direction",
            "allow_exact_matches",
            "max_distance"
        ]
    ),
    body: join_body::<ASOF>,
    dry_run: Some(join_dry_run_body::<ASOF>),
    explain: Some(join_explain_body::<ASOF>),
    generic: None,
};

/// The row of `r8join_overlap()`, as [`JOIN`].
pub(crate) const JOIN_OVERLAP: crate::exports::Own = crate::exports::Own {
    name: "R8::join_overlap",
    params: join_params!(["bounds"], ["point", "point_y", "endpoints", "endpoints_y"]),
    body: join_body::<OVERLAP>,
    dry_run: Some(join_dry_run_body::<OVERLAP>),
    explain: Some(join_explain_body::<OVERLAP>),
    generic: None,
};

/// The row of the function `f`: [`PLAIN`], [`ASOF`], or [`OVERLAP`].
fn own(f: usize) -> &'static crate::exports::Own {
    match f {
        ASOF => &JOIN_ASOF,
        OVERLAP => &JOIN_OVERLAP,
        _ => &JOIN,
    }
}

/// A call of a join, read from its checked arguments, whose `how`,
/// `relationship`, `must_match`, `search_direction`, and `bounds` the
/// declaration restricts to their values.
struct OwnCall {
    /// The qualified name of the function.
    function: &'static str,
    x: Robj,
    y: Robj,
    args: Args,
    threads: i32,
}

/// The arguments of a join, as the core takes them, owned.
struct Args {
    by: Option<Vec<String>>,
    by_y: Option<Vec<String>>,
    how: How,
    relationship: Relationship,
    must_match: MustMatch,
    suffix_y: Option<String>,
    /// The ordered match of an as-of and an overlap join.
    ordered: Option<OrderedArgs>,
    /// The setting `memory_limit`, which [`read_call()`] reads.
    memory_limit: rtemis_r8::memory::MemoryLimit,
}

/// The arguments of the ordered match of an as-of and an overlap join
/// ([`Ordered`]), owned.
enum OrderedArgs {
    AsOf {
        asof: String,
        asof_y: Option<String>,
        search_direction: SearchDirection,
        allow_exact_matches: bool,
        max_distance: Option<MaxDistance>,
    },
    Overlap {
        point: Option<String>,
        point_y: Option<String>,
        endpoints: Option<Vec<String>>,
        endpoints_y: Option<Vec<String>>,
        bounds: Option<Bounds>,
    },
}

/// The call of the join `f` of the checked arguments `argv`, `n` of them in
/// the order of its row's `params`, or the refusal of the options of the
/// threads (`super::call_threads()`).
fn read_own_call(
    f: usize,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
) -> Result<std::result::Result<OwnCall, Robj>> {
    let row = own(f);
    if n != row.params.len() {
        return Err(Error::Other(format!(
            "the body of `{}` takes {} arguments, and received {n}",
            row.name,
            row.params.len()
        )));
    }
    let at = |name: &str| -> SEXP {
        let k = row.params.iter().position(|p| *p == name).unwrap_or(0);
        unsafe { *argv.add(k) as SEXP }
    };
    let text = |name: &str| -> Result<String> {
        crate::rview::string_elt(at(name), 0)
            .map(|s| s.into_owned())
            .ok_or_else(|| Error::Other(format!("`{name}` is not one string")))
    };
    let outside = |name: &str| Error::Other(format!("`{name}` is outside its values"));
    let threads = match super::call_threads(at("n_threads"))? {
        Ok(t) => t,
        Err(refused) => return Ok(Err(refused)),
    };
    let how = How::parse(&text("how")?).ok_or_else(|| outside("how"))?;
    let relationship =
        Relationship::parse(&text("relationship")?).ok_or_else(|| outside("relationship"))?;
    let must_match = MustMatch::parse(&text("must_match")?).ok_or_else(|| outside("must_match"))?;
    let first = |name: &str| names_arg(at(name)).and_then(|v| v.into_iter().next());
    let ordered = match f {
        ASOF => {
            let search_direction = SearchDirection::parse(&text("search_direction")?)
                .ok_or_else(|| outside("search_direction"))?;
            let exact = at("allow_exact_matches");
            let one = sexptype(exact) == SEXPTYPE::LGLSXP && crate::rview::xlen(exact) == 1;
            let allow_exact_matches = match one.then(|| crate::rview::int_elt(exact, 0)) {
                Some(0) => false,
                Some(1) => true,
                _ => return Err(outside("allow_exact_matches")),
            };
            Some(OrderedArgs::AsOf {
                asof: text("asof")?,
                asof_y: first("asof_y"),
                search_direction,
                allow_exact_matches,
                max_distance: max_distance_of(at("max_distance")),
            })
        }
        OVERLAP => {
            let bounds = match first("bounds") {
                Some(b) => Some(Bounds::parse(&b).ok_or_else(|| outside("bounds"))?),
                None => None,
            };
            Some(OrderedArgs::Overlap {
                point: first("point"),
                point_y: first("point_y"),
                endpoints: names_arg(at("endpoints")),
                endpoints_y: names_arg(at("endpoints_y")),
                bounds,
            })
        }
        _ => None,
    };
    let robj = |name: &str| unsafe { Robj::from_sexp(at(name)) };
    Ok(Ok(OwnCall {
        function: row.name,
        x: robj("x"),
        y: robj("y"),
        args: Args {
            by: names_arg(at("by")),
            by_y: names_arg(at("by_y")),
            how,
            relationship,
            must_match,
            suffix_y: first("suffix_y"),
            ordered,
            memory_limit: rtemis_r8::memory::MemoryLimit::Available,
        },
        threads,
    }))
}

/// The greatest distance of an as-of match that the R object `x` gives:
/// `None` for `NULL`; a duration for a `difftime` of one element, in its
/// unit; an integer for an integer of one element without a class, and a
/// number for a double, `NA_integer_` as `NaN`; and the description of any
/// other object, which the core refuses (`join_max_distance`).
fn max_distance_of(x: SEXP) -> Option<MaxDistance> {
    if is_null(x) {
        return None;
    }
    let one = crate::rview::xlen(x) == 1;
    let integer = (one && sexptype(x) == SEXPTYPE::INTSXP)
        .then(|| crate::rview::int_elt(x, 0))
        .filter(|v| *v != i32::MIN);
    let number = match sexptype(x) {
        SEXPTYPE::REALSXP if one => Some(crate::rview::real_elt(x, 0)),
        SEXPTYPE::INTSXP if one => Some(integer.map_or(f64::NAN, f64::from)),
        _ => None,
    };
    let other = || MaxDistance::Other(crate::diagnostic::received_of(x));
    let Some(value) = number else {
        return Some(other());
    };
    if crate::rview::inherits(x, "difftime") {
        // The units of R's `difftime`.
        let unit = unsafe { Robj::from_sexp(x) }
            .get_attrib("units")
            .and_then(|u| u.as_str().map(str::to_string));
        let unit = match unit.as_deref() {
            Some("secs") => DurationUnit::Seconds,
            Some("mins") => DurationUnit::Minutes,
            Some("hours") => DurationUnit::Hours,
            Some("days") => DurationUnit::Days,
            Some("weeks") => DurationUnit::Weeks,
            _ => return Some(other()),
        };
        return Some(MaxDistance::Duration { value, unit });
    }
    let classed = !is_null(crate::rview::attr(x, crate::rview::sym_class()));
    Some(match integer {
        _ if classed => other(),
        Some(v) => MaxDistance::Integer(v),
        None => MaxDistance::Number(value),
    })
}

/// A value, or the refusal, an object of class `r8_refused`, in its place.
fn settled(v: Robj) -> std::result::Result<Robj, Robj> {
    if super::is_refusal(&v) { Err(v) } else { Ok(v) }
}

/// The body of the join `F` ([`own()`]): the join of [`r8_table_join()`]. A
/// refusal is the slot's (`crate::exports::refuse()`), and the routine
/// `native` raises the call's message at its `verbosity`.
///
/// # Safety
///
/// R8's routine `native` calls it with the checked arguments of the call, in
/// the order of the row's `params`.
unsafe extern "C" fn join_body<const F: usize>(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    crate::exports::own_status(result, err, || {
        let c = match read_own_call(F, argv, n)? {
            Ok(c) => c,
            Err(refused) => return Ok(Err(refused)),
        };
        Ok(settled(r8_table_join(c)?))
    })
}

/// The dry-run body of the join `F`, for `r8dry_run(r8join(...))`: the
/// description of [`r8_table_join_dry_run()`], as the list of `rows_after`
/// and `join` that R8's `dry_run_stop_from()` signals.
///
/// # Safety
///
/// As [`join_body`].
unsafe extern "C" fn join_dry_run_body<const F: usize>(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    crate::exports::own_status(result, err, || {
        let c = match read_own_call(F, argv, n)? {
            Ok(c) => c,
            Err(refused) => return Ok(Err(refused)),
        };
        let d = match settled(r8_table_join_dry_run(c)?) {
            Ok(d) => d,
            Err(refused) => return Ok(Err(refused)),
        };
        let rows_after = crate::rview::list_member(unsafe { d.get() }, "rows_after")
            .map_or_else(|| ().into(), |v| unsafe { Robj::from_sexp(v) });
        Ok(Ok(List::from_names_and_values(
            ["rows_after", "join"],
            [rows_after, d],
        )?
        .into()))
    })
}

/// The plan body of the join `F`, for `r8explain(r8join(...))`: the plan of
/// [`r8_table_join_plan()`], which R8's `signal_explained()` signals.
///
/// # Safety
///
/// As [`join_body`].
unsafe extern "C" fn join_explain_body<const F: usize>(
    _inputs: *const rtemis_r8::abi::CallInputs,
    argv: *const rtemis_r8::abi::Sexp,
    n: usize,
    result: *mut rtemis_r8::abi::Sexp,
    err: *mut rtemis_r8::abi::Error,
) -> rtemis_r8::abi::Status {
    crate::exports::own_status(result, err, || {
        let c = match read_own_call(F, argv, n)? {
            Ok(c) => c,
            Err(refused) => return Ok(Err(refused)),
        };
        Ok(settled(r8_table_join_plan(c)?))
    })
}

/// `f` of the table values `x` and `y` of a call, interruptible where either
/// is long, on the call's `threads`.
fn with_tables(
    x: &Robj,
    y: &Robj,
    threads: i32,
    f: impl FnOnce(SEXP, SEXP) -> Result<Robj>,
) -> Result<Robj> {
    let (x, y) = unsafe { (x.get(), y.get()) };
    let long = crate::interrupt::long(x) || crate::interrupt::long(y);
    crate::interrupt::interruptible_if(long, || with_threads(threads, || f(x, y)))
}

/// The join of the table values `x` and `y` of the call `c` by the keys `by`
/// of `x` and `by_y` of `y`, and for an as-of and an overlap join by their
/// ordered match: the rows of the kind `how`, checked against `relationship`
/// and `must_match`, with `suffix_y` on the names of the columns of `y` that
/// `x` holds. The result is a value of the type of `x` where the call
/// guarantees one, and a raven otherwise; a semi and an anti join keep the
/// identity of `x`. The keys that the call takes by default, the intervals of
/// a missing endpoint, the sorts of an ordered join that memory refused, the
/// rules that the result keeps and leaves,
/// and the column types that it changes are noted for the call's messages
/// (`join_by_default`, `join_endpoints_missing`, `join_sort_memory`,
/// `join_rules`, `join_types`).
/// The value, or an object of class `r8_refused`.
fn r8_table_join(c: OwnCall) -> Result<Robj> {
    let OwnCall {
        function,
        x,
        y,
        args,
        threads,
    } = c;
    with_tables(&x, &y, threads, |x, y| table_join(x, y, function, args))
}

/// The description of the result of the join of the call `c`, for
/// `r8dry_run(r8join(...))`: the core reads and matches the keys and runs
/// every check of the call, and gathers no cell
/// (`rtemis_r8::table::join::dry_run()`). The dry run notes no message.
///
/// The list: `rows`, `rows_after`, `rows_y`; `columns`, the columns of `x`
/// then those of `y`, as vectors `table`, `column`, `to`, `change`, `type`,
/// and `type_to`; `keys`, as vectors `x`, `y`, `type_x`, and `type_y`;
/// `by_default`; `x_unmatched`, `x_several`, `y_unmatched`, and `y_several`;
/// `relationship_found`; `result_type`, the qualified name of the result's
/// type; and `rules`, as vectors `table`, `position`, `id`, and `kept`, in the
/// order of each table's rules, `x`'s first. Counts are doubles. Or an object
/// of class `r8_refused`.
fn r8_table_join_dry_run(c: OwnCall) -> Result<Robj> {
    let OwnCall {
        function,
        x,
        y,
        args,
        threads,
    } = c;
    with_tables(&x, &y, threads, |x, y| {
        let (hx, hy, args) = match read_call(x, y, args) {
            Ok(read) => read,
            Err(refused) => return Ok(refused),
        };
        let x_type = hx.q.to_string();
        let described = args.with_call(|call| {
            rtemis_r8::table::join::dry_run(
                RView::Whole(x),
                hx.def(),
                &x_type,
                RView::Whole(y),
                hy.def(),
                call,
            )
        });
        match described {
            Ok(d) => description(d),
            Err(e) => Ok(join_refused(&e, function)),
        }
    })
}

/// The plan of the join of the call `c`, for `r8explain(r8join(...))`: the
/// core reads and matches the keys and runs every check of the call, and
/// gathers no cell (`rtemis_r8::table::join::explain()`). Every node is
/// `pending`. A list of `nodes`, or an object of class `r8_refused`.
fn r8_table_join_plan(c: OwnCall) -> Result<Robj> {
    let OwnCall {
        function,
        x,
        y,
        args,
        threads,
    } = c;
    with_tables(&x, &y, threads, |x, y| {
        let (hx, hy, args) = match read_call(x, y, args) {
            Ok(read) => read,
            Err(refused) => return Ok(refused),
        };
        let info = PlanCall {
            x: &hx.q,
            y: &hy.q,
            host: "r",
            lookup: &*hx.docs,
        };
        let plan = args.with_call(|call| {
            rtemis_r8::table::join::explain(
                RView::Whole(x),
                hx.def(),
                RView::Whole(y),
                hy.def(),
                call,
                &info,
            )
        });
        match plan {
            Ok(p) => crate::irser::to_r(&p).map_err(|e| Error::Other(e.to_string())),
            Err(e) => Ok(join_refused(&e, function)),
        }
    })
}

/// A count or a position of the description of a table call's dry run as
/// R's integer, `NA` above `i32::MAX`. No count of the description of a
/// join, an unpivot, or a pivot reaches it: the core refuses a table and a
/// result of more rows than `MAX_ROWS`, 2^31 - 1 (`join_rows`,
/// `unpivot_rows`, `pivot_rows`), before it describes the call.
pub(super) fn r_count(n: u64) -> Rint {
    i32::try_from(n).map_or_else(|_| Rint::na(), Rint::from)
}

/// The list of the description `d` that [`r8_table_join_dry_run`] gives,
/// with the qualified name of the result's type that the core gives, and
/// `ordered`, the ordered match of an as-of or an overlap join, `NULL` for
/// another.
fn description(d: JoinChanges) -> Result<Robj> {
    let text = |x: Vec<Option<String>>| -> Robj {
        x.into_iter()
            .map(|s| s.map_or_else(Rstr::na, Rstr::from))
            .collect::<Strings>()
            .into()
    };
    let count = |n: u64| Robj::from(r_count(n));
    let cols = &d.columns;
    let mut columns = List::from_values([
        text(
            cols.iter()
                .map(|c| Some(c.table.name().to_string()))
                .collect(),
        ),
        text(cols.iter().map(|c| Some(c.column.clone())).collect()),
        text(cols.iter().map(|c| c.to.clone()).collect()),
        text(
            cols.iter()
                .map(|c| Some(c.change.name().to_string()))
                .collect(),
        ),
        text(cols.iter().map(|c| c.ty.clone()).collect()),
        text(cols.iter().map(|c| c.ty_to.clone()).collect()),
    ]);
    columns.set_names(["table", "column", "to", "change", "type", "type_to"])?;
    let mut keys = List::from_values([
        text(d.keys.iter().map(|k| Some(k.x.clone())).collect()),
        text(d.keys.iter().map(|k| Some(k.y.clone())).collect()),
        text(d.keys.iter().map(|k| Some(k.type_x.clone())).collect()),
        text(d.keys.iter().map(|k| Some(k.type_y.clone())).collect()),
    ]);
    keys.set_names(["x", "y", "type_x", "type_y"])?;
    // The rules of both tables in the order of each table's rules, `x`'s
    // first, each with whether the result keeps it, and for a rule of `y` that
    // the result holds as a rule of `x`, that rule.
    type Rule<'d> = &'d rtemis_r8::diagnostic::join_rules::JoinRule;
    let mut rules: Vec<(Rule, bool, Option<Rule>)> = d
        .rules
        .kept
        .iter()
        .map(|r| (r, true, None))
        .chain(d.rules.equal.iter().map(|e| (&e.rule, true, Some(&e.of))))
        .chain(d.rules.left.iter().map(|r| (r, false, None)))
        .collect();
    rules.sort_by(|(a, ..), (b, ..)| (&a.table, a.position).cmp(&(&b.table, b.position)));
    let mut rules = List::from_values([
        text(rules.iter().map(|(r, ..)| Some(r.table.clone())).collect()),
        rules
            .iter()
            .map(|(r, ..)| r_count(r.position as u64 + 1))
            .collect::<Integers>()
            .into(),
        text(rules.iter().map(|(r, ..)| r.id.clone()).collect()),
        Robj::from(
            rules
                .iter()
                .map(|(_, kept, _)| *kept)
                .collect::<Vec<bool>>(),
        ),
        text(
            rules
                .iter()
                .map(|(r, kept, _)| kept.then(|| r.id_to.clone().or_else(|| r.id.clone()))?)
                .collect(),
        ),
        rules
            .iter()
            .map(|(.., of)| of.map_or_else(Rint::na, |r| r_count(r.position as u64 + 1)))
            .collect::<Integers>()
            .into(),
    ]);
    rules.set_names(["table", "position", "id", "kept", "id_to", "equal_to"])?;
    // The ordered match of an as-of or an overlap join; `NULL` for a join by
    // equal keys alone.
    let ordered: Robj = match d.ordered {
        Some(o) => list!(
            x = o.x,
            y = o.y,
            condition = o.condition,
            max_distance = o.max_distance.map_or_else(|| Robj::from(()), Robj::from),
            x_missing = count(o.x_missing),
            y_missing = count(o.y_missing)
        )
        .into(),
        None => ().into(),
    };
    let mut out = List::from_values([
        count(d.rows),
        count(d.rows_after),
        count(d.rows_y),
        columns.into(),
        keys.into(),
        Robj::from(d.by_default),
        count(d.x_unmatched),
        count(d.x_several),
        count(d.y_unmatched),
        count(d.y_several),
        Robj::from(d.relationship_found.name()),
        Robj::from(d.result_type.as_str()),
        rules.into(),
        ordered,
    ]);
    out.set_names([
        "rows",
        "rows_after",
        "rows_y",
        "columns",
        "keys",
        "by_default",
        "x_unmatched",
        "x_several",
        "y_unmatched",
        "y_several",
        "relationship_found",
        "result_type",
        "rules",
        "ordered",
    ])?;
    Ok(out.into())
}

impl Args {
    /// `f` of the call of the arguments, in the scope of the keys of strings
    /// that the call makes in UTF-8 (`crate::text_keys`), which ends with it.
    fn with_call<R>(&self, f: impl FnOnce(&Join<'_>) -> R) -> R {
        fn names(v: &Option<Vec<String>>) -> Option<Vec<&str>> {
            v.as_ref().map(|b| b.iter().map(String::as_str).collect())
        }
        let _keys = crate::text_keys::scope();
        let (by, by_y) = (names(&self.by), names(&self.by_y));
        let (ends, ends_y) = match &self.ordered {
            Some(OrderedArgs::Overlap {
                endpoints,
                endpoints_y,
                ..
            }) => (names(endpoints), names(endpoints_y)),
            _ => (None, None),
        };
        let ordered = self.ordered.as_ref().map(|o| match o {
            OrderedArgs::AsOf {
                asof,
                asof_y,
                search_direction,
                allow_exact_matches,
                max_distance,
            } => Ordered::AsOf(AsOf {
                asof,
                asof_y: asof_y.as_deref(),
                search_direction: *search_direction,
                allow_exact_matches: *allow_exact_matches,
                max_distance: max_distance.as_ref(),
            }),
            OrderedArgs::Overlap {
                point,
                point_y,
                bounds,
                ..
            } => Ordered::Overlap(Overlap {
                point: point.as_deref(),
                point_y: point_y.as_deref(),
                endpoints: ends.as_deref(),
                endpoints_y: ends_y.as_deref(),
                bounds: *bounds,
            }),
        });
        f(&Join {
            by: by.as_deref(),
            by_y: by_y.as_deref(),
            how: self.how,
            relationship: self.relationship,
            must_match: self.must_match,
            suffix_y: self.suffix_y.as_deref(),
            memory_limit: self.memory_limit,
            threads: threads(),
            ordered,
        })
    }
}

/// The two tables of a join and its arguments `args` with the setting
/// `memory_limit`, or the refusal of a value that is not a table or of a
/// source of the setting whose value is not a number of bytes.
fn read_call(x: SEXP, y: SEXP, mut args: Args) -> std::result::Result<(Held, Held, Args), Robj> {
    let hx = Held::from_value(x).map_err(|e| not_held_refusal_of(e, "x", x))?;
    let hy = Held::from_value(y).map_err(|e| not_held_refusal_of(e, "y", y))?;
    args.memory_limit = match crate::settings::memory_limit() {
        Ok(Ok(m)) => m,
        Ok(Err(refused)) => return Err(refused),
        Err(e) => return Err(internal("the setting `memory_limit`", &e.to_string())),
    };
    Ok((hx, hy, args))
}

/// The refusal `e` of a join of the function `function`.
fn join_refused(e: &JoinRefusal, function: &str) -> Robj {
    refusal(&join_diagnostic(e, function))
}

/// The diagnostic of the refusal `e` of a join of the function `function`.
fn join_diagnostic(e: &JoinRefusal, function: &str) -> Diagnostic {
    let mut d = Diagnostic::refusal(e, &RSyntax);
    d.function = Some(function.to_string());
    d
}

/// The strings of the character vector `x`, `None` for `NULL`; the empty
/// string stands for a missing one, which names no column.
fn names_arg(x: SEXP) -> Option<Vec<String>> {
    (!is_null(x)).then(|| {
        strings(x)
            .into_iter()
            .map(|s| s.map(|s| s.into_owned()).unwrap_or_default())
            .collect()
    })
}

/// [`r8_table_join`] of the tables `x` and `y`, of the function `function`
/// and the arguments `args`. The caller keeps `x`, `y`, and the arguments
/// protected for the call.
fn table_join(x: SEXP, y: SEXP, function: &str, args: Args) -> Result<Robj> {
    let (hx, hy, args) = match read_call(x, y, args) {
        Ok(read) => read,
        Err(refused) => return Ok(refused),
    };
    if let Some(start) = crate::bench::run_start() {
        return traced_join(x, y, &hx, &hy, &args, function, start);
    }
    let joined = match args.with_call(|call| {
        rtemis_r8::table::join::join(RView::Whole(x), hx.def(), RView::Whole(y), hy.def(), call)
    }) {
        Ok(j) => j,
        Err(e) => return Ok(join_refused(&e, function)),
    };
    join_value(&hx, &hy, args.how, joined)
}

/// [`table_join`] of a call that `r8bench()` watches, which started at
/// `start`, seconds on the clock: the core runs traced, and the record of the
/// call takes the plan with the times of `check`, the core's stages, and
/// `gather`, or, for a refusal, the plan of the refusal (`crate::bench`).
fn traced_join(
    x: SEXP,
    y: SEXP,
    hx: &Held,
    hy: &Held,
    args: &Args,
    function: &str,
    start: f64,
) -> Result<Robj> {
    let info = PlanCall {
        x: &hx.q,
        y: &hy.q,
        host: "r",
        lookup: &*hx.docs,
    };
    let traced = args.with_call(|call| {
        rtemis_r8::table::join::traced(
            RView::Whole(x),
            hx.def(),
            RView::Whole(y),
            hy.def(),
            call,
            &info,
        )
    });
    let before = crate::bench::secs(traced.stamps.entered) - start;
    match traced.result {
        Ok((joined, mut plan)) => {
            let core_end = stamp_core(&mut plan, &traced.stamps, before);
            let value = join_value(hx, hy, args.how, joined);
            let gathered = crate::bench::clock() - start;
            stamp(&mut plan, "gather", core_end, gathered);
            crate::bench::ran(plan, gathered);
            value
        }
        Err(e) => {
            let d = join_diagnostic(&e, function);
            let mut plan =
                args.with_call(|call| failed_plan(call, "r", &traced.stamps, &d.code, &d.headline));
            let end = stamp_core(&mut plan, &traced.stamps, before);
            finish(&mut plan, Status::Failed, end);
            crate::bench::refused(plan, end);
            Ok(refusal(&d))
        }
    }
}

/// The value of the join `joined` of the tables `hx` and `hy` of the kind
/// `how`, with the notes of its messages.
fn join_value(hx: &Held, hy: &Held, how: How, joined: Joined) -> Result<Robj> {
    // The core gives the messages that the call raises; the notes raise them
    // in the order of `JoinMessages::codes()`. spec: R8/joins#rules
    crate::conversion::note_join(joined.messages(how));
    if how.filters() {
        return rows_of_x(hx, &joined);
    }
    joined_value(hx, hy, joined)
}

/// The value of a semi and an anti join: the rows of `x` that `joined` gives,
/// every column of `x` in its place, of the type and the identity of `x`
/// ([`with_columns`]).
fn rows_of_x(hx: &Held, joined: &Joined) -> Result<Robj> {
    let cols: Vec<usize> = (0..hx.names.len()).collect();
    match &joined.x_rows {
        None => with_columns(hx, &cols, hx.rows, &|k| hx.column(k), ExtractCall::Join),
        Some(at) => {
            let from: Vec<SEXP> = cols.iter().map(|&k| hx.column(k)).collect();
            let writes = match crate::strings::writes_for(from.iter().copied())? {
                Ok(w) => w,
                Err(refused) => return Ok(refused),
            };
            let rows = gather_rows(&from, at, None, writes);
            with_columns(
                hx,
                &cols,
                at.len() as u64,
                &|k| unsafe { VECTOR_ELT(rows.get(), k as R_xlen_t) },
                ExtractCall::Join,
            )
        }
    }
}

/// The value of a left, an inner, a right, and a full join: each column of
/// the result from its source in `joined`, the columns of `x` shared where
/// its rows are the rows of `x`, each once and in order, and gathered
/// otherwise, with a missing cell at a row that only `y` has; the columns of
/// `y` gathered, with a missing cell at a row of `x` that matches none; and
/// each key of a right and a full join with the key of `y` at the rows that
/// only `y` has. spec: R8/joins#the-result
fn joined_value(hx: &Held, hy: &Held, joined: Joined) -> Result<Robj> {
    let Joined {
        rows,
        x_rows,
        y_rows,
        columns,
        table,
        ..
    } = joined;
    // The columns of `x`, in its order.
    let x_cols: Vec<SEXP> = (0..hx.names.len()).map(|k| hx.column(k)).collect();
    // The columns of `y` outside its keys, in the order of the result.
    let y_at = y_rows.as_deref().unwrap_or(&[]);
    let y_used: Vec<usize> = columns
        .iter()
        .filter_map(|c| match c.source {
            Source::Y(j) => Some(j),
            _ => None,
        })
        .collect();
    let y_cols: Vec<SEXP> = y_used.iter().map(|&j| hy.column(j)).collect();
    // The form of the writes of the strings of the columns gathered.
    let x_from: &[SEXP] = if x_rows.is_some() { &x_cols } else { &[] };
    let writes = match crate::strings::writes_for(x_from.iter().chain(&y_cols).copied())? {
        Ok(w) => w,
        Err(refused) => return Ok(refused),
    };
    let x_gathered = x_rows
        .as_deref()
        .map(|at| gather_rows(&x_cols, at, at.contains(&NONE).then(missing_fill), writes));
    let x_column = |k: usize| match &x_gathered {
        Some(g) => unsafe { VECTOR_ELT(g.get(), k as R_xlen_t) },
        None => x_cols[k],
    };
    let y_gathered = gather_rows(
        &y_cols,
        y_at,
        y_at.contains(&NONE).then(missing_fill),
        writes,
    );
    let mut out: Vec<SEXP> = Vec::with_capacity(columns.len());
    let mut next_y = 0;
    for c in &columns {
        let v = match c.source {
            Source::X(i) => x_column(i),
            Source::Key { x: i, y: j } => {
                let v = x_column(i);
                if let Some(xr) = &x_rows
                    && xr.last() == Some(&NONE)
                {
                    key_of_y_alone(v, hy.column(j), xr, y_at)?;
                }
                v
            }
            Source::Y(_) => {
                let v = unsafe { VECTOR_ELT(y_gathered.get(), next_y as R_xlen_t) };
                next_y += 1;
                v
            }
        };
        out.push(v);
    }
    let q = if table.keeps_type {
        hx.q.clone()
    } else {
        let q = raven();
        if !matches!(hx.docs.find(&q), Some(TypeDef::Table(_))) {
            return Err(Error::Other("`R8::Raven` is not registered".to_string()));
        }
        q
    };
    let names: Vec<&str> = columns.iter().map(|c| c.name.as_str()).collect();
    unsafe {
        let names = Rf_protect(crate::value::strings(&names));
        let value = value_of(&q, &out, names, table.meta, &*hx.docs, rows as u64);
        Rf_unprotect(1);
        value
    }
}

/// Writes into `v`, a key of `x` gathered at the rows `x_rows` of the result,
/// the cells of `y_key`, the key of `y` that it pairs with, at the rows `y_rows`
/// where a row has no row of `x`: the rows that only `y` has, which are the
/// last. The two keys are of one kind (`join_outer_kinds`), and `y_key` takes
/// the storage of `v` where it differs. spec: R8/joins#the-result
fn key_of_y_alone(v: SEXP, y_key: SEXP, x_rows: &[u32], y_rows: &[u32]) -> Result<()> {
    let t = sexptype(v);
    let from: Robj = if sexptype(y_key) == t {
        unsafe { Robj::from_sexp(y_key) }
    } else {
        unsafe {
            let c = Rf_protect(Rf_coerceVector(y_key, t));
            let r = Robj::from_sexp(c);
            Rf_unprotect(1);
            r
        }
    };
    let y_key = unsafe { from.get() };
    let start = x_rows.iter().rposition(|&r| r != NONE).map_or(0, |k| k + 1);
    // The rows of the result that only `y` has, with their rows of `y`.
    let alone = || {
        y_rows[start..x_rows.len()]
            .iter()
            .enumerate()
            .map(move |(k, &j)| (start + k, j as R_xlen_t))
    };
    unsafe {
        match t {
            SEXPTYPE::REALSXP => {
                let p = REAL(v);
                alone().for_each(|(r, j)| *p.add(r) = REAL_ELT(y_key, j));
            }
            SEXPTYPE::INTSXP => {
                let p = INTEGER(v);
                alone().for_each(|(r, j)| *p.add(r) = INTEGER_ELT(y_key, j));
            }
            SEXPTYPE::LGLSXP => {
                let p = LOGICAL(v);
                alone().for_each(|(r, j)| *p.add(r) = LOGICAL_ELT(y_key, j));
            }
            SEXPTYPE::STRSXP => {
                alone().for_each(|(r, j)| SET_STRING_ELT(v, r as R_xlen_t, STRING_ELT(y_key, j)));
            }
            _ => {
                return Err(Error::Other(format!(
                    "a key of a right or a full join is stored as {t:?}"
                )));
            }
        }
    }
    Ok(())
}

extendr_module! {
    mod join;
}

#[cfg(test)]
mod tests {
    use extendr_api::prelude::*;

    use super::r_count;

    #[test]
    fn a_count_above_the_integers_of_r_is_na() {
        assert_eq!(r_count(0), Rint::from(0));
        assert_eq!(r_count(i32::MAX as u64), Rint::from(i32::MAX));
        assert!(r_count(i32::MAX as u64 + 1).is_na());
        assert!(r_count(u64::MAX).is_na());
    }
}
