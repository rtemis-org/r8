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
use rtemis_r8::table::join::plan::failed_plan;
use rtemis_r8::table::join::{
    AsOf, Bounds, DurationUnit, How, Join, JoinChanges, JoinRefusal, Joined, MaxDistance,
    MustMatch, NONE, Ordered, Overlap, PlanCall, Relationship, SearchDirection, Source,
};

use super::{
    Held, gather_at, internal, not_held_refusal_of, raven, refusal, threads, value_of,
    with_columns, with_threads,
};
use crate::rview::{RView, is_null, sexptype, strings};

/// The parameters that every join takes, before its own, in the order of its
/// declaration.
macro_rules! join_params {
    ($($own:literal),*) => {
        &[
            "x",
            "y",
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
    params: join_params!(),
    body: join_body::<PLAIN>,
    dry_run: Some(join_dry_run_body::<PLAIN>),
    explain: Some(join_explain_body::<PLAIN>),
    generic: None,
};

/// The row of `r8join_asof()`, as [`JOIN`].
pub(crate) const JOIN_ASOF: crate::exports::Own = crate::exports::Own {
    name: "R8::join_asof",
    params: join_params!(
        "asof",
        "asof_y",
        "search_direction",
        "allow_exact_matches",
        "max_distance"
    ),
    body: join_body::<ASOF>,
    dry_run: Some(join_dry_run_body::<ASOF>),
    explain: Some(join_explain_body::<ASOF>),
    generic: None,
};

/// The row of `r8join_overlap()`, as [`JOIN`].
pub(crate) const JOIN_OVERLAP: crate::exports::Own = crate::exports::Own {
    name: "R8::join_overlap",
    params: join_params!("point", "point_y", "endpoints", "endpoints_y", "bounds"),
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
fn read_call(
    x: SEXP,
    y: SEXP,
    mut args: Args,
) -> std::result::Result<(Held, Held, Args), Robj> {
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
    let messages = joined.messages(how);
    if let Some(m) = messages.memory {
        crate::conversion::note_memory_share(m.clone());
    }
    if let Some(d) = messages.default_keys {
        crate::conversion::note_default_keys(d.clone());
    }
    if let Some(m) = messages.endpoints {
        crate::conversion::note_endpoints_missing(m.clone());
    }
    if let Some(r) = messages.rules {
        crate::conversion::note_join_rules(r.clone());
    }
    if let Some(t) = messages.types {
        crate::conversion::note_join_types(t.clone());
    }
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
        None => with_columns(hx, &cols, hx.rows, &|i| hx.column(i), None),
        Some(at) => {
            let from: Vec<SEXP> = cols.iter().map(|&k| hx.column(k)).collect();
            let writes = match crate::strings::writes_for(from.iter().copied())? {
                Ok(w) => w,
                Err(refused) => return Ok(refused),
            };
            let rows = gather_at(&from, at, false, writes);
            with_columns(
                hx,
                &cols,
                at.len() as u64,
                &|i| unsafe { VECTOR_ELT(rows.get(), i as R_xlen_t) },
                None,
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
        .map(|at| gather_at(&x_cols, at, at.contains(&NONE), writes));
    let x_column = |k: usize| match &x_gathered {
        Some(g) => unsafe { VECTOR_ELT(g.get(), k as R_xlen_t) },
        None => x_cols[k],
    };
    let y_gathered = gather_at(&y_cols, y_at, y_at.contains(&NONE), writes);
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
